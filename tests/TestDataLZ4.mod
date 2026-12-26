MODULE TestDataLZ4;

IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, ArrayOfChar, ArrayOfByte, DataLZ4;

TYPE
    TEST = Testing.TEST;

CONST
    TEXT = "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non proident, sunt in culpa qui officia deserunt mollit anim id est laborum.";
    M = "TestDataLZ4";

VAR
    org, comp, dcomp : ARRAY 1024 OF SYSTEM.BYTE;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE EqualBytes(VAR a-, b- : ARRAY OF SYSTEM.BYTE; n : LENGTH): BOOLEAN;
    VAR i : LENGTH;
    BEGIN
        FOR i := 0 TO n - 1 DO
            IF a[i] # b[i] THEN RETURN FALSE END;
        END;
        RETURN TRUE
    END EqualBytes;

    PROCEDURE CheckRoundTrip(n : LENGTH; id : LONGINT): INTEGER;
    VAR clen, dlen : INTEGER;
    BEGIN
        ArrayOfByte.Fill(comp, 0);
        ArrayOfByte.Fill(dcomp, 0);
        clen := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), LEN(comp), SYSTEM.ADR(org[0]), n);
        Assert(clen > 0, id);
        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(dcomp[0]), LEN(dcomp), SYSTEM.ADR(comp[0]), clen);
        Assert(dlen = n, id);
        Assert(EqualBytes(org, dcomp, n), id);
        RETURN clen
    END CheckRoundTrip;

    PROCEDURE TestMaxEncodeSize;
    BEGIN
        Assert(DataLZ4.MaxEncodeSize(0) = 16, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(1) = 17, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(12) = 28, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(254) = 270, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(255) = 272, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(256) = 273, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(510) = 528, __LINE__);
        Assert(DataLZ4.MaxEncodeSize(1024) = 1044, __LINE__);
    END TestMaxEncodeSize;

    PROCEDURE TestEncodeErrors;
    VAR res : INTEGER;
    BEGIN
        (* Negative and oversized source lengths *)
        res := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), LEN(comp), SYSTEM.ADR(org[0]), -1);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        res := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), LEN(comp), SYSTEM.ADR(org[0]), 01000000H);
        Assert(res = DataLZ4.ERROR_SRC_TO_LARGE, __LINE__);

        (* Destination smaller than MaxEncodeSize *)
        res := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), 0, SYSTEM.ADR(org[0]), 32);
        Assert(res = DataLZ4.ERROR_DST_TO_SMALL, __LINE__);

        res := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), DataLZ4.MaxEncodeSize(32) - 1, SYSTEM.ADR(org[0]), 32);
        Assert(res = DataLZ4.ERROR_DST_TO_SMALL, __LINE__);
    END TestEncodeErrors;

    PROCEDURE TestEncodeDecodeRoundTrips;
    VAR
        txtOrg, txtComp, txtDcomp : ARRAY 512 OF CHAR;
        i, clen, dlen : INTEGER;
        len : LENGTH;
        seed : UNSIGNED32;
        pat : ARRAY 64 OF CHAR;
    BEGIN
        (* Original Lorem Ipsum text *)
        len := ArrayOfChar.Length(TEXT);
        ArrayOfChar.Assign(txtOrg, TEXT);
        ArrayOfChar.FillChar(txtComp, 00X);
        ArrayOfChar.FillChar(txtDcomp, 00X);

        clen := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(txtComp[0]), LEN(txtComp), SYSTEM.ADR(txtOrg[0]), len + 1);
        Assert((clen > 0) & (clen < len + 1), __LINE__);

        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(txtDcomp[0]), LEN(txtDcomp), SYSTEM.ADR(txtComp[0]), clen);
        Assert(dlen = len + 1, __LINE__);
        Assert(ArrayOfChar.Compare(txtOrg, txtDcomp) = 0, __LINE__);

        (* Exact destination buffer size boundaries *)
        clen := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(txtComp[0]), DataLZ4.MaxEncodeSize(len + 1), SYSTEM.ADR(txtOrg[0]), len + 1);
        Assert(clen > 0, __LINE__);
        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(txtDcomp[0]), len + 1, SYSTEM.ADR(txtComp[0]), clen);
        Assert(dlen = len + 1, __LINE__);
        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(txtDcomp[0]), len, SYSTEM.ADR(txtComp[0]), clen);
        Assert(dlen = DataLZ4.ERROR_DST_TO_SMALL, __LINE__);

        (* Short inputs 0..12 bytes encode as pure literals and round-trip *)
        clen := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(comp[0]), LEN(comp), SYSTEM.ADR(org[0]), 0);
        Assert(clen = 0, __LINE__);
        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(dcomp[0]), LEN(dcomp), SYSTEM.ADR(comp[0]), clen);
        Assert(dlen = 0, __LINE__);

        FOR i := 1 TO 12 DO
            org[i - 1] := SYSTEM.BYTE(ORD('a') + i - 1);
            clen := CheckRoundTrip(i, __LINE__);
            Assert(clen = i + 1, __LINE__);
        END;

        (* Minimum match-search length (13 bytes): compressible & incompressible *)
        FOR i := 0 TO 12 DO org[i] := SYSTEM.BYTE(ORD('A')) END;
        IGNORE(CheckRoundTrip(13, __LINE__));

        FOR i := 0 TO 12 DO org[i] := SYSTEM.BYTE(ORD('A') + i) END;
        IGNORE(CheckRoundTrip(13, __LINE__));

        (* Long RLE match (700 identical bytes -> multi-byte match length >= 270 and coff = 1) *)
        FOR i := 0 TO 699 DO org[i] := SYSTEM.BYTE(ORD('A')) END;
        clen := CheckRoundTrip(700, __LINE__);
        Assert(clen < 30, __LINE__);

        (* Periodic patterns with coff = 3 and coff = 5 (overlapping match copy + tail bytes) *)
        FOR i := 0 TO 399 DO org[i] := SYSTEM.BYTE(ORD('a') + (i MOD 3)) END;
        clen := CheckRoundTrip(400, __LINE__);
        Assert(clen < 30, __LINE__);

        FOR i := 0 TO 402 DO org[i] := SYSTEM.BYTE(ORD('0') + (i MOD 5)) END;
        clen := CheckRoundTrip(403, __LINE__);
        Assert(clen < 30, __LINE__);

        (* Incompressible pseudo-random data (600 bytes -> step acceleration & multi-byte literal len >= 270) *)
        seed := 012345678H;
        FOR i := 0 TO 599 DO
            seed := seed * 1664525 + 1013904223;
            org[i] := SYSTEM.BYTE(SYSTEM.LSH(seed, -24));
        END;
        clen := CheckRoundTrip(600, __LINE__);
        Assert(clen >= 600, __LINE__);

        (* Immediate consecutive matches (literalLen = 0 token) *)
        ArrayOfChar.Assign(pat, "12345678____abcdefgh~~~~12345678abcdefgh_tail1234567890");
        len := ArrayOfChar.Length(pat);
        FOR i := 0 TO INTEGER(len) - 1 DO org[i] := SYSTEM.BYTE(pat[i]) END;
        clen := CheckRoundTrip(len, __LINE__);
        Assert(clen < len, __LINE__);

        (* Backwards match extension after accelerated stepping through incompressible bytes *)
        seed := UNSIGNED32(09E3779B9H);
        FOR i := 0 TO 15 DO org[i] := SYSTEM.BYTE(ORD('A') + i) END;
        FOR i := 16 TO 350 DO
            seed := seed * 1664525 + 1013904223;
            org[i] := SYSTEM.BYTE(SYSTEM.LSH(seed, -24));
        END;
        FOR i := 0 TO 15 DO org[351 + i] := SYSTEM.BYTE(ORD('A') + i) END;
        FOR i := 367 TO 399 DO org[i] := SYSTEM.BYTE(i MOD 256) END;
        IGNORE(CheckRoundTrip(400, __LINE__));

        (* Binary data with NUL (00X) and 0FFX bytes *)
        FOR i := 0 TO 299 DO
            IF (i MOD 17) < 6 THEN org[i] := SYSTEM.BYTE(0)
            ELSIF (i MOD 17) < 10 THEN org[i] := SYSTEM.BYTE(0FFH)
            ELSE org[i] := SYSTEM.BYTE(i MOD 256) END;
        END;
        IGNORE(CheckRoundTrip(300, __LINE__));
    END TestEncodeDecodeRoundTrips;

    PROCEDURE TestLargeBufferOver64K;
    CONST BIG_LEN = 70000;
    VAR
        bigOrg, bigComp, bigDcomp : POINTER TO ARRAY OF SYSTEM.BYTE;
        i, clen, dlen : INTEGER;
        seed : UNSIGNED32;
        ok : BOOLEAN;
    BEGIN
        NEW(bigOrg, BIG_LEN);
        NEW(bigComp, DataLZ4.MaxEncodeSize(BIG_LEN));
        NEW(bigDcomp, BIG_LEN);
        Assert((bigOrg # NIL) & (bigComp # NIL) & (bigDcomp # NIL), __LINE__);

        (* Pseudo-random >64KiB payload with stale hash offsets >0FFFFH and valid local match *)
        seed := UNSIGNED32(0DEADBEEFH);
        FOR i := 0 TO BIG_LEN - 1 DO
            seed := seed * 1664525 + 1013904223;
            bigOrg[i] := SYSTEM.BYTE(SYSTEM.LSH(seed, -24));
        END;
        (* Repeat bytes from offset 0 at offset 66000 (> 65535 away: must NOT emit invalid offset) *)
        FOR i := 0 TO 15 DO bigOrg[66000 + i] := bigOrg[i] END;
        (* Repeat bytes from offset 66100 at offset 67000 (< 65535 away: valid match) *)
        FOR i := 0 TO 31 DO bigOrg[67000 + i] := bigOrg[66100 + i] END;

        clen := DataLZ4.BlockEncodeRaw(SYSTEM.ADR(bigComp[0]), LEN(bigComp^), SYSTEM.ADR(bigOrg[0]), BIG_LEN);
        Assert(clen > 0, __LINE__);
        dlen := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(bigDcomp[0]), LEN(bigDcomp^), SYSTEM.ADR(bigComp[0]), clen);
        Assert(dlen = BIG_LEN, __LINE__);

        ok := TRUE;
        FOR i := 0 TO BIG_LEN - 1 DO
            IF bigOrg[i] # bigDcomp[i] THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        DISPOSE(bigOrg);
        DISPOSE(bigComp);
        DISPOSE(bigDcomp);
    END TestLargeBufferOver64K;

    PROCEDURE TestDecodeCraftedAndErrors;
    VAR
        inbuf, outbuf : ARRAY 64 OF SYSTEM.BYTE;
        i, res : INTEGER;
    BEGIN
        (* Empty input decodes to 0 bytes *)
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 0);
        Assert(res = 0, __LINE__);

        (* Negative and oversized source lengths *)
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), -1);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 01000000H);
        Assert(res = DataLZ4.ERROR_SRC_TO_LARGE, __LINE__);

        (* Crafted valid pure-literals block: "Hello" *)
        inbuf[0] := SYSTEM.BYTE(050H);
        inbuf[1] := SYSTEM.BYTE(ORD('H'));
        inbuf[2] := SYSTEM.BYTE(ORD('e'));
        inbuf[3] := SYSTEM.BYTE(ORD('l'));
        inbuf[4] := SYSTEM.BYTE(ORD('l'));
        inbuf[5] := SYSTEM.BYTE(ORD('o'));
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 6);
        Assert(res = 5, __LINE__);
        Assert((outbuf[0] = SYSTEM.BYTE(ORD('H'))) & (outbuf[4] = SYSTEM.BYTE(ORD('o'))), __LINE__);

        (* Crafted valid block ending directly after a match (exits WHILE slen > 0 at line 96): "abcdabcd" *)
        inbuf[0] := SYSTEM.BYTE(040H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(ORD('b'));
        inbuf[3] := SYSTEM.BYTE(ORD('c'));
        inbuf[4] := SYSTEM.BYTE(ORD('d'));
        inbuf[5] := SYSTEM.BYTE(004H);
        inbuf[6] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 7);
        Assert(res = 8, __LINE__);
        FOR i := 0 TO 3 DO
            Assert(outbuf[i] = outbuf[i + 4], __LINE__);
        END;

        (* Crafted overlapping RLE match: 1 literal 'X' + match len 8 (nibble 4 + 4) at offset 1 -> 9 'X' *)
        inbuf[0] := SYSTEM.BYTE(014H);
        inbuf[1] := SYSTEM.BYTE(ORD('X'));
        inbuf[2] := SYSTEM.BYTE(001H);
        inbuf[3] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 4);
        Assert(res = 9, __LINE__);
        FOR i := 0 TO 8 DO Assert(outbuf[i] = SYSTEM.BYTE(ORD('X')), __LINE__) END;

        (* Crafted exact 15-byte literal length with extension byte 0 *)
        inbuf[0] := SYSTEM.BYTE(0F0H);
        inbuf[1] := SYSTEM.BYTE(000H);
        FOR i := 0 TO 14 DO inbuf[2 + i] := SYSTEM.BYTE(ORD('a') + i) END;
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 17);
        Assert(res = 15, __LINE__);
        FOR i := 0 TO 14 DO Assert(outbuf[i] = SYSTEM.BYTE(ORD('a') + i), __LINE__) END;

        (* Crafted exact 19-byte match length with extension byte 0 *)
        inbuf[0] := SYSTEM.BYTE(01FH);
        inbuf[1] := SYSTEM.BYTE(ORD('Z'));
        inbuf[2] := SYSTEM.BYTE(001H);
        inbuf[3] := SYSTEM.BYTE(000H);
        inbuf[4] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 5);
        Assert(res = 20, __LINE__);
        FOR i := 0 TO 19 DO Assert(outbuf[i] = SYSTEM.BYTE(ORD('Z')), __LINE__) END;

        (* Error: truncated literal length extension *)
        inbuf[0] := SYSTEM.BYTE(0F0H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 1);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        inbuf[0] := SYSTEM.BYTE(0F0H);
        inbuf[1] := SYSTEM.BYTE(0FFH);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 2);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: truncated literal payload (literalLen > slen) *)
        inbuf[0] := SYSTEM.BYTE(050H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(ORD('b'));
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 3);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: destination too small for literals *)
        inbuf[0] := SYSTEM.BYTE(050H);
        FOR i := 1 TO 5 DO inbuf[i] := SYSTEM.BYTE(ORD('a')) END;
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), 4, SYSTEM.ADR(inbuf[0]), 6);
        Assert(res = DataLZ4.ERROR_DST_TO_SMALL, __LINE__);

        (* Error: truncated match offset (slen < 2) *)
        inbuf[0] := SYSTEM.BYTE(010H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(001H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 3);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: match offset = 0 *)
        inbuf[0] := SYSTEM.BYTE(010H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(000H);
        inbuf[3] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 4);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: match offset > decoded length *)
        inbuf[0] := SYSTEM.BYTE(010H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(002H);
        inbuf[3] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 4);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: match with 0 decoded bytes so far *)
        inbuf[0] := SYSTEM.BYTE(000H);
        inbuf[1] := SYSTEM.BYTE(001H);
        inbuf[2] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 3);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: truncated match length extension *)
        inbuf[0] := SYSTEM.BYTE(01FH);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(001H);
        inbuf[3] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 4);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        inbuf[4] := SYSTEM.BYTE(0FFH);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), LEN(outbuf), SYSTEM.ADR(inbuf[0]), 5);
        Assert(res = DataLZ4.ERROR_INVALID_DATA, __LINE__);

        (* Error: destination too small for match copy *)
        inbuf[0] := SYSTEM.BYTE(010H);
        inbuf[1] := SYSTEM.BYTE(ORD('a'));
        inbuf[2] := SYSTEM.BYTE(001H);
        inbuf[3] := SYSTEM.BYTE(000H);
        res := DataLZ4.BlockDecodeRaw(SYSTEM.ADR(outbuf[0]), 4, SYSTEM.ADR(inbuf[0]), 4);
        Assert(res = DataLZ4.ERROR_DST_TO_SMALL, __LINE__);
    END TestDecodeCraftedAndErrors;

BEGIN
    Testing.Begin(test, M);

    TestMaxEncodeSize();
    TestEncodeErrors();
    TestEncodeDecodeRoundTrips();
    TestLargeBufferOver64K();
    TestDecodeCraftedAndErrors();

    Testing.End(test);
END Run;

END TestDataLZ4.
