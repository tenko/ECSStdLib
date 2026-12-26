MODULE TestArrayOfByte;
IMPORT Testing := O2Testing IN Std, SYSTEM, ArrayOfByte IN Std;

TYPE
    TEST = Testing.TEST;
    BYTE = SYSTEM.BYTE;

CONST
    M = "TestArrayOfByte";

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE AllEqualVal(VAR a- : ARRAY OF BYTE; val : INTEGER): BOOLEAN;
    VAR i : LENGTH;
    BEGIN
        FOR i := 0 TO LEN(a) - 1 DO
            IF UNSIGNED8(a[i]) # UNSIGNED8(val) THEN RETURN FALSE END;
        END;
        RETURN TRUE
    END AllEqualVal;

    PROCEDURE TestFillAndZero;
    VAR
        s : ARRAY 64 OF UNSIGNED32;
        b1 : ARRAY 1 OF BYTE;
        b7 : ARRAY 7 OF BYTE;
        b8 : ARRAY 8 OF BYTE;
        b9 : ARRAY 9 OF BYTE;
        b15 : ARRAY 15 OF BYTE;
        b16 : ARRAY 16 OF BYTE;
        b19 : ARRAY 19 OF BYTE;
        i : LENGTH;
        ok : BOOLEAN;
    BEGIN
        (* Zero on UNSIGNED32 array *)
        ArrayOfByte.Zero(s);
        ok := TRUE;
        FOR i := 0 TO LEN(s) - 1 DO
            IF s[i] # 0 THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        (* Fill with low-nibble, high-nibble, mixed-nibble, and 0FFH values *)
        ArrayOfByte.Fill(s, BYTE(01H));
        ok := TRUE;
        FOR i := 0 TO LEN(s) - 1 DO
            IF s[i] # 01010101H THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(s, BYTE(0A5H));
        ok := TRUE;
        FOR i := 0 TO LEN(s) - 1 DO
            IF s[i] # UNSIGNED32(0A5A5A5A5H) THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(s, BYTE(0F0H));
        ok := TRUE;
        FOR i := 0 TO LEN(s) - 1 DO
            IF s[i] # UNSIGNED32(0F0F0F0F0H) THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(s, BYTE(0FFH));
        ok := TRUE;
        FOR i := 0 TO LEN(s) - 1 DO
            IF s[i] # UNSIGNED32(0FFFFFFFFH) THEN ok := FALSE END;
        END;
        Assert(ok, __LINE__);

        (* Fill & Zero across 8-byte word boundaries (1, 7, 8, 9, 15, 16, 19 bytes) *)
        ArrayOfByte.Fill(b1, BYTE(0A5H));  Assert(AllEqualVal(b1, 0A5H), __LINE__);
        ArrayOfByte.Zero(b1);              Assert(AllEqualVal(b1, 0), __LINE__);
        ArrayOfByte.Fill(b7, BYTE(05AH));  Assert(AllEqualVal(b7, 05AH), __LINE__);
        ArrayOfByte.Zero(b7);              Assert(AllEqualVal(b7, 0), __LINE__);
        ArrayOfByte.Fill(b8, BYTE(0C3H));  Assert(AllEqualVal(b8, 0C3H), __LINE__);
        ArrayOfByte.Zero(b8);              Assert(AllEqualVal(b8, 0), __LINE__);
        ArrayOfByte.Fill(b9, BYTE(0FFH));  Assert(AllEqualVal(b9, 0FFH), __LINE__);
        ArrayOfByte.Zero(b9);              Assert(AllEqualVal(b9, 0), __LINE__);
        ArrayOfByte.Fill(b15, BYTE(081H)); Assert(AllEqualVal(b15, 081H), __LINE__);
        ArrayOfByte.Zero(b15);             Assert(AllEqualVal(b15, 0), __LINE__);
        ArrayOfByte.Fill(b16, BYTE(03CH)); Assert(AllEqualVal(b16, 03CH), __LINE__);
        ArrayOfByte.Zero(b16);             Assert(AllEqualVal(b16, 0), __LINE__);
        ArrayOfByte.Fill(b19, BYTE(0E7H)); Assert(AllEqualVal(b19, 0E7H), __LINE__);
        ArrayOfByte.Zero(b19);             Assert(AllEqualVal(b19, 0), __LINE__);
    END TestFillAndZero;

    PROCEDURE TestCopy;
    VAR
        bs, bd : ARRAY 64 OF BYTE;
        small : ARRAY 11 OF BYTE;
        i : LENGTH;
        ok : BOOLEAN;
    BEGIN
        (* Full copy with cnt = -1 and cnt = 0 using distinct byte values *)
        FOR i := 0 TO LEN(bs) - 1 DO bs[i] := BYTE((i * 7 + 3) MOD 256) END;
        ArrayOfByte.Zero(bd);
        ArrayOfByte.Copy(bd, bs, -1);
        Assert(ArrayOfByte.Equal(bd, bs), __LINE__);

        ArrayOfByte.Zero(bd);
        ArrayOfByte.Copy(bd, bs, 0);
        Assert(ArrayOfByte.Equal(bd, bs), __LINE__);

        (* Partial copy with cnt across word boundaries leaves tail untouched *)
        ArrayOfByte.Fill(bd, BYTE(0AAH));
        ArrayOfByte.Copy(bd, bs, 1);
        Assert((bd[0] = bs[0]) & (UNSIGNED8(bd[1]) = 0AAH), __LINE__);

        ArrayOfByte.Fill(bd, BYTE(0AAH));
        ArrayOfByte.Copy(bd, bs, 7);
        ok := TRUE;
        FOR i := 0 TO 6 DO IF bd[i] # bs[i] THEN ok := FALSE END END;
        FOR i := 7 TO 63 DO IF UNSIGNED8(bd[i]) # 0AAH THEN ok := FALSE END END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(bd, BYTE(0AAH));
        ArrayOfByte.Copy(bd, bs, 8);
        ok := TRUE;
        FOR i := 0 TO 7 DO IF bd[i] # bs[i] THEN ok := FALSE END END;
        FOR i := 8 TO 63 DO IF UNSIGNED8(bd[i]) # 0AAH THEN ok := FALSE END END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(bd, BYTE(0AAH));
        ArrayOfByte.Copy(bd, bs, 19);
        ok := TRUE;
        FOR i := 0 TO 18 DO IF bd[i] # bs[i] THEN ok := FALSE END END;
        FOR i := 19 TO 63 DO IF UNSIGNED8(bd[i]) # 0AAH THEN ok := FALSE END END;
        Assert(ok, __LINE__);

        (* Copy clamping when LEN(dst) < LEN(src) and LEN(src) < LEN(dst) *)
        ArrayOfByte.Zero(small);
        ArrayOfByte.Copy(small, bs, 100);
        ok := TRUE;
        FOR i := 0 TO LEN(small) - 1 DO IF small[i] # bs[i] THEN ok := FALSE END END;
        Assert(ok, __LINE__);

        ArrayOfByte.Fill(bd, BYTE(055H));
        ArrayOfByte.Copy(bd, small, 100);
        ok := TRUE;
        FOR i := 0 TO LEN(small) - 1 DO IF bd[i] # small[i] THEN ok := FALSE END END;
        FOR i := LEN(small) TO LEN(bd) - 1 DO IF UNSIGNED8(bd[i]) # 055H THEN ok := FALSE END END;
        Assert(ok, __LINE__);
    END TestCopy;

    PROCEDURE TestIsZero;
    VAR
        b1 : ARRAY 1 OF BYTE;
        b7 : ARRAY 7 OF BYTE;
        b19 : ARRAY 19 OF BYTE;
        bs : ARRAY 64 OF BYTE;
        i : LENGTH;
    BEGIN
        (* 1-byte array *)
        ArrayOfByte.Zero(b1); Assert(ArrayOfByte.IsZero(b1), __LINE__);
        b1[0] := BYTE(080H);  Assert(~ArrayOfByte.IsZero(b1), __LINE__);

        (* 7-byte (tail-only) array: test every position *)
        ArrayOfByte.Zero(b7); Assert(ArrayOfByte.IsZero(b7), __LINE__);
        FOR i := 0 TO 6 DO
            b7[i] := BYTE(01H);
            Assert(~ArrayOfByte.IsZero(b7), __LINE__);
            b7[i] := BYTE(0);
        END;
        Assert(ArrayOfByte.IsZero(b7), __LINE__);

        (* 19-byte (2 full words + 3 tail bytes): test every single byte position *)
        ArrayOfByte.Zero(b19); Assert(ArrayOfByte.IsZero(b19), __LINE__);
        FOR i := 0 TO 18 DO
            b19[i] := BYTE(0FFH);
            Assert(~ArrayOfByte.IsZero(b19), __LINE__);
            b19[i] := BYTE(0);
        END;
        Assert(ArrayOfByte.IsZero(b19), __LINE__);

        (* 64-byte array *)
        ArrayOfByte.Zero(bs); Assert(ArrayOfByte.IsZero(bs), __LINE__);
        bs[63] := BYTE(01H);  Assert(~ArrayOfByte.IsZero(bs), __LINE__);
    END TestIsZero;

    PROCEDURE TestEqual;
    VAR
        a1, b1 : ARRAY 1 OF BYTE;
        a7, b7 : ARRAY 7 OF BYTE;
        a19, b19 : ARRAY 19 OF BYTE;
        bs, bd : ARRAY 64 OF BYTE;
        bss : ARRAY 32 OF BYTE;
        i : LENGTH;
    BEGIN
        (* Length mismatch *)
        ArrayOfByte.Fill(bs, BYTE(1));
        ArrayOfByte.Fill(bss, BYTE(1));
        Assert(~ArrayOfByte.Equal(bs, bss), __LINE__);
        Assert(~ArrayOfByte.Equal(bss, bs), __LINE__);

        (* 1-byte *)
        a1[0] := BYTE(42); b1[0] := BYTE(42);
        Assert(ArrayOfByte.Equal(a1, b1), __LINE__);
        b1[0] := BYTE(43);
        Assert(~ArrayOfByte.Equal(a1, b1), __LINE__);

        (* 7-byte (tail-only): single-byte diff at every index *)
        FOR i := 0 TO 6 DO a7[i] := BYTE(i + 10); b7[i] := BYTE(i + 10) END;
        Assert(ArrayOfByte.Equal(a7, b7), __LINE__);
        FOR i := 0 TO 6 DO
            b7[i] := BYTE(0FFH);
            Assert(~ArrayOfByte.Equal(a7, b7), __LINE__);
            b7[i] := a7[i];
        END;

        (* 19-byte (2 words + 3 tail bytes): single-byte diff at every index *)
        FOR i := 0 TO 18 DO a19[i] := BYTE(i * 3 + 1); b19[i] := BYTE(i * 3 + 1) END;
        Assert(ArrayOfByte.Equal(a19, b19), __LINE__);
        FOR i := 0 TO 18 DO
            b19[i] := BYTE(0);
            Assert(~ArrayOfByte.Equal(a19, b19), __LINE__);
            b19[i] := a19[i];
        END;

        (* 64-byte *)
        ArrayOfByte.Fill(bs, BYTE(1));
        ArrayOfByte.Fill(bd, BYTE(1));
        Assert(ArrayOfByte.Equal(bs, bd), __LINE__);
        ArrayOfByte.Fill(bd, BYTE(2));
        Assert(~ArrayOfByte.Equal(bs, bd), __LINE__);
        Assert(~ArrayOfByte.Equal(bd, bs), __LINE__);
    END TestEqual;

    PROCEDURE TestHash;
    VAR
        nul1 : ARRAY 1 OF BYTE;
        a1 : ARRAY 1 OF BYTE;
        h6 : ARRAY 6 OF BYTE;
        h8 : ARRAY 8 OF BYTE;
        h9 : ARRAY 9 OF BYTE;
        h17 : ARRAY 17 OF BYTE;
        bin10 : ARRAY 10 OF BYTE;
        str : ARRAY 20 OF CHAR;
        i : LENGTH;
    BEGIN
        (* 1-byte NUL and 'a' *)
        nul1[0] := BYTE(0);
        Assert(ArrayOfByte.Hash(nul1) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0AF63BD4C8601B7DFH, 0050C5D1FH)), __LINE__);
        a1[0] := BYTE(ORD('a'));
        Assert(ArrayOfByte.Hash(a1) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0AF63DC4C8601EC8CH, 0E40C292CH)), __LINE__);

        (* 6 bytes: "foobar" (tail-only on 64-bit) *)
        str := "foobar";
        FOR i := 0 TO 5 DO h6[i] := BYTE(str[i]) END;
        Assert(ArrayOfByte.Hash(h6) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 085944171F73967E8H, 0BF9CF968H)), __LINE__);

        (* 8 bytes: "01234567" (exact 1 word on 64-bit, 2 words on 32-bit) *)
        str := "01234567";
        FOR i := 0 TO 7 DO h8[i] := BYTE(str[i]) END;
        Assert(ArrayOfByte.Hash(h8) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0593C2A4DD0080BFDH, 0D97F649DH)), __LINE__);

        (* 9 bytes: "012345678" (1 word + 1 tail byte on 64-bit) *)
        str := "012345678";
        FOR i := 0 TO 8 DO h9[i] := BYTE(str[i]) END;
        Assert(ArrayOfByte.Hash(h9) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0A947A7387DABFFBFH, 0088B6FBFH)), __LINE__);

        (* 17 bytes: "0123456789abcdefX" (2 words + 1 tail byte on 64-bit) *)
        str := "0123456789abcdefX";
        FOR i := 0 TO 16 DO h17[i] := BYTE(str[i]) END;
        Assert(ArrayOfByte.Hash(h17) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0353D21CF45A643DFH, 01244E7FFH)), __LINE__);

        (* 10-byte binary array with embedded 00H and 0FFH bytes *)
        bin10[0] := BYTE(000H); bin10[1] := BYTE(001H); bin10[2] := BYTE(0FFH); bin10[3] := BYTE(000H);
        bin10[4] := BYTE(080H); bin10[5] := BYTE(07FH); bin10[6] := BYTE(0AAH); bin10[7] := BYTE(055H);
        bin10[8] := BYTE(000H); bin10[9] := BYTE(0FFH);
        Assert(ArrayOfByte.Hash(bin10) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 029F625EB1F772D0CH, 077D200ACH)), __LINE__);
    END TestHash;

BEGIN
    Testing.Begin(test, M);

    TestFillAndZero();
    TestCopy();
    TestIsZero();
    TestEqual();
    TestHash();

    Testing.End(test);
END Run;

END TestArrayOfByte.
