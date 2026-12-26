MODULE TestADTStream;
IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, Const, ADTStream, Str := String, ArrayOfChar, DateTime;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTStream";

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestNullStream;
    VAR
        fn : ADTStream.NullStream;
        str : Str.STRING;
        buf : ARRAY 8 OF SYSTEM.BYTE;
        i : INTEGER;
    BEGIN
        str := NIL;
        Assert(fn.Readable(), __LINE__);
        Assert(fn.Writeable(), __LINE__);
        Assert(~fn.Seekable(), __LINE__);

        (* WriteBytes with explicit length, non-zero start, clamping, and length < 0 *)
        FOR i := 0 TO 7 DO buf[i] := SYSTEM.BYTE(i + 1) END;
        Assert(fn.WriteBytes(buf, 0, 5) = 5, __LINE__);
        Assert(fn.WriteBytes(buf, 0, -1) = 8, __LINE__);
        Assert(fn.WriteBytes(buf, 3, 2) = 2, __LINE__);
        Assert(fn.WriteBytes(buf, 6, 5) = 2, __LINE__);
        Assert(fn.WriteBytes(buf, 3, -1) = 5, __LINE__);
        Assert(fn.WriteBytes(buf, 10, 2) = 0, __LINE__);
        Assert(fn.WriteBytes(buf, -1, 2) = 0, __LINE__);

        (* ReadBytes zeroes only requested [start .. start + length - 1] *)
        FOR i := 0 TO 7 DO buf[i] := SYSTEM.BYTE(0AAH) END;
        Assert(fn.ReadBytes(buf, 0, 4) = 4, __LINE__);
        FOR i := 0 TO 3 DO Assert(buf[i] = SYSTEM.BYTE(0), __LINE__) END;
        FOR i := 4 TO 7 DO Assert(buf[i] = SYSTEM.BYTE(0AAH), __LINE__) END;

        FOR i := 0 TO 7 DO buf[i] := SYSTEM.BYTE(055H) END;
        Assert(fn.ReadBytes(buf, 2, 3) = 3, __LINE__);
        Assert((buf[0] = SYSTEM.BYTE(055H)) & (buf[1] = SYSTEM.BYTE(055H)), __LINE__);
        FOR i := 2 TO 4 DO Assert(buf[i] = SYSTEM.BYTE(0), __LINE__) END;
        FOR i := 5 TO 7 DO Assert(buf[i] = SYSTEM.BYTE(055H), __LINE__) END;
        Assert(fn.ReadBytes(buf, 10, 2) = 0, __LINE__);

        (* ReadBytes with length < 0 zeroes entire buffer *)
        Assert(fn.ReadBytes(buf, 0, -1) = 8, __LINE__);
        FOR i := 0 TO 7 DO Assert(buf[i] = SYSTEM.BYTE(0), __LINE__) END;

        (* WriteString / ReadLine / Format* on NullStream *)
        fn.WriteString('test123'); fn.WriteNL();
        fn.WriteString('123test');
        Assert(fn.ReadLine(str), __LINE__);
        Assert(str^ = '', __LINE__);

        fn.FormatString("abc", 5, 0, Const.Left);
        fn.FormatInteger(42, 4, Const.Zero);
        fn.FormatReal(1.5, 2, 0, Const.Fix);
        fn.FormatCardinal(255, 16, 0, Const.Alt + Const.Upper);
        fn.FormatDateTime(DateTime.EncodeDate(2020, 1, 1), "%y-%m-%d");
        Assert(~fn.HasError(), __LINE__);

        Str.Dispose(str);
    END TestNullStream;

    PROCEDURE TestMemoryStreamOpenClose;
    VAR
        fm : ADTStream.MemoryStream;
        str : Str.STRING;
    BEGIN
        str := NIL;
        Assert(fm.Closed(), __LINE__);
        Assert(fm.Readable(), __LINE__);
        Assert(fm.Writeable(), __LINE__);
        Assert(fm.Seekable(), __LINE__);

        (* Closing an already-closed stream sets error *)
        fm.Close();
        Assert(fm.HasError(), __LINE__);
        Assert(fm.LastError() = Const.ErrorAlreadyOpen, __LINE__);
        fm.ClearError();
        Assert(~fm.HasError(), __LINE__);
        Assert(fm.LastError() = ADTStream.OK, __LINE__);

        (* Open below minimum size clamps to 64 *)
        Assert(fm.Open(0), __LINE__);
        Assert(~fm.Closed(), __LINE__);
        Assert(fm.Tell() = 0, __LINE__);

        (* Second Open while already open returns FALSE *)
        Assert(~fm.Open(64), __LINE__);

        (* ToString on empty stream *)
        fm.ToString(str);
        Assert(str^ = '', __LINE__);

        (* Close and re-open with explicit size > 64 *)
        fm.Close();
        Assert(fm.Closed(), __LINE__);
        Assert(fm.Tell() = 0, __LINE__);
        Assert(~fm.HasError(), __LINE__);

        Assert(fm.Open(128), __LINE__);
        Assert(~fm.Closed(), __LINE__);
        fm.Close();

        Str.Dispose(str);
    END TestMemoryStreamOpenClose;

    PROCEDURE TestMemoryStreamReadWriteAndGrow;
    VAR
        fm : ADTStream.MemoryStream;
        str : Str.STRING;
        wbuf, rbuf : ARRAY 16 OF SYSTEM.BYTE;
        i : INTEGER;
        ch : CHAR;
        b : SYSTEM.BYTE;
        u8 : UNSIGNED8; s8 : SIGNED8;
        u16 : UNSIGNED16; s16 : SIGNED16;
        u32 : UNSIGNED32; s32 : SIGNED32;
        u64 : UNSIGNED64; s64 : SIGNED64;
        iv : INTEGER; lv : LONGINT;
        r32 : REAL32; r64 : REAL64;
    BEGIN
        str := NIL;
        Assert(fm.Open(0), __LINE__);

        (* Multi-line WriteString / ReadLine *)
        fm.WriteString('test123'); fm.WriteNL();
        fm.WriteString('123test');
        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.Tell() = 0, __LINE__);
        Assert(fm.ReadLine(str) & (str^ = 'test123'), __LINE__);
        Assert(fm.ReadLine(str) & (str^ = '123test'), __LINE__);
        Assert(~fm.ReadLine(str), __LINE__);

        (* ToString copies full stream regardless of pos *)
        Assert(fm.Seek(3, ADTStream.SeekSet) = 3, __LINE__);
        fm.ToString(str);
        Assert(ArrayOfChar.StartsWith(str^, 'test123'), __LINE__);
        fm.Close();

        (* Automatic growth beyond initial 64-byte capacity (200 bytes) *)
        Assert(fm.Open(0), __LINE__);
        FOR i := 0 TO 199 DO
            fm.WriteChar(CHR(ORD('A') + (i MOD 26)));
        END;
        Assert(fm.Tell() = 200, __LINE__);
        fm.ToString(str);
        Assert(ArrayOfChar.Length(str^) = 200, __LINE__);
        Assert((str^[0] = 'A') & (str^[25] = 'Z') & (str^[199] = CHR(ORD('A') + (199 MOD 26))), __LINE__);

        (* ReadLine on long line (> 64 bytes) *)
        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.ReadLine(str), __LINE__);
        Assert(ArrayOfChar.Length(str^) = 200, __LINE__);
        Assert(~fm.ReadLine(str), __LINE__);
        fm.Close();

        (* WriteBytes overwrite in middle, overwrite + append across end, and ReadBytes *)
        Assert(fm.Open(0), __LINE__);
        fm.WriteString('abcdefghij');
        Assert(fm.Tell() = 10, __LINE__);

        (* Overwrite bytes 2..4 with 'XYZ' *)
        wbuf[0] := SYSTEM.BYTE(ORD('X'));
        wbuf[1] := SYSTEM.BYTE(ORD('Y'));
        wbuf[2] := SYSTEM.BYTE(ORD('Z'));
        Assert(fm.Seek(2, ADTStream.SeekSet) = 2, __LINE__);
        Assert(fm.WriteBytes(wbuf, 0, 3) = 3, __LINE__);
        Assert(fm.Tell() = 5, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'abXYZfghij', __LINE__);

        (* Overwrite bytes 8..9 AND append 3 new bytes beyond last *)
        wbuf[0] := SYSTEM.BYTE(ORD('1'));
        wbuf[1] := SYSTEM.BYTE(ORD('2'));
        wbuf[2] := SYSTEM.BYTE(ORD('3'));
        wbuf[3] := SYSTEM.BYTE(ORD('4'));
        wbuf[4] := SYSTEM.BYTE(ORD('5'));
        Assert(fm.Seek(8, ADTStream.SeekSet) = 8, __LINE__);
        Assert(fm.WriteBytes(wbuf, 0, 5) = 5, __LINE__);
        Assert(fm.Tell() = 13, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'abXYZfgh12345', __LINE__);

        (* ReadBytes: partial read at EOF and length < 0 *)
        Assert(fm.Seek(10, ADTStream.SeekSet) = 10, __LINE__);
        Assert(fm.ReadBytes(rbuf, 0, 10) = 3, __LINE__);
        Assert((rbuf[0] = SYSTEM.BYTE(ORD('3'))) & (rbuf[1] = SYSTEM.BYTE(ORD('4'))) & (rbuf[2] = SYSTEM.BYTE(ORD('5'))), __LINE__);
        Assert(fm.ReadBytes(rbuf, 0, 10) = 0, __LINE__);

        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.ReadBytes(rbuf, 0, -1) = 13, __LINE__);
        Assert((rbuf[0] = SYSTEM.BYTE(ORD('a'))) & (rbuf[12] = SYSTEM.BYTE(ORD('5'))), __LINE__);

        (* WriteBytes with length < 0 appends full buffer *)
        FOR i := 0 TO 15 DO wbuf[i] := SYSTEM.BYTE(ORD('0') + (i MOD 10)) END;
        Assert(fm.WriteBytes(wbuf, 0, -1) = 16, __LINE__);
        Assert(fm.Tell() = 29, __LINE__);

        (* WriteBytes & ReadBytes with non-zero start treat length as byte count *)
        Assert(fm.Truncate(0) = 0, __LINE__);
        FOR i := 0 TO 15 DO wbuf[i] := SYSTEM.BYTE(ORD('A') + i) END;
        Assert(fm.WriteBytes(wbuf, 3, 4) = 4, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'DEFG', __LINE__);

        FOR i := 0 TO 15 DO rbuf[i] := SYSTEM.BYTE(ORD('.')) END;
        Assert(fm.Seek(1, ADTStream.SeekSet) = 1, __LINE__);
        Assert(fm.ReadBytes(rbuf, 4, 3) = 3, __LINE__);
        Assert((rbuf[3] = SYSTEM.BYTE(ORD('.'))) & (rbuf[4] = SYSTEM.BYTE(ORD('E'))) &
               (rbuf[5] = SYSTEM.BYTE(ORD('F'))) & (rbuf[6] = SYSTEM.BYTE(ORD('G'))) &
               (rbuf[7] = SYSTEM.BYTE(ORD('.'))), __LINE__);
        fm.Close();

        (* Inherited binary typed Read/Write methods *)
        Assert(fm.Open(0), __LINE__);
        fm.WriteByte(SYSTEM.BYTE(05AH));
        fm.WriteChar('Q');
        fm.WriteU8(UNSIGNED8(200));
        fm.WriteS8(-42);
        fm.WriteU16(UNSIGNED16(50000));
        fm.WriteS16(-12345);
        fm.WriteU32(UNSIGNED32(3000000000));
        fm.WriteS32(-1000000);
        fm.WriteU64(UNSIGNED64(123456789012345));
        fm.WriteS64(-987654321098765);
        fm.WriteInteger(-777);
        fm.WriteLongInt(888888);
        fm.WriteReal32(3.5);
        fm.WriteReal64(-12.25);

        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.ReadByte(b) & (b = SYSTEM.BYTE(05AH)), __LINE__);
        Assert(fm.ReadChar(ch) & (ch = 'Q'), __LINE__);
        Assert(fm.ReadU8(u8) & (u8 = 200), __LINE__);
        Assert(fm.ReadS8(s8) & (s8 = -42), __LINE__);
        Assert(fm.ReadU16(u16) & (u16 = 50000), __LINE__);
        Assert(fm.ReadS16(s16) & (s16 = -12345), __LINE__);
        Assert(fm.ReadU32(u32) & (u32 = UNSIGNED32(3000000000)), __LINE__);
        Assert(fm.ReadS32(s32) & (s32 = -1000000), __LINE__);
        Assert(fm.ReadU64(u64) & (u64 = UNSIGNED64(123456789012345)), __LINE__);
        Assert(fm.ReadS64(s64) & (s64 = -987654321098765), __LINE__);
        Assert(fm.ReadInteger(iv) & (iv = -777), __LINE__);
        Assert(fm.ReadLongInt(lv) & (lv = 888888), __LINE__);
        Assert(fm.ReadReal32(r32) & (r32 = 3.5), __LINE__);
        Assert(fm.ReadReal64(r64) & (r64 = -12.25), __LINE__);
        Assert(~fm.ReadByte(b), __LINE__);

        fm.Close();
        Str.Dispose(str);
    END TestMemoryStreamReadWriteAndGrow;

    PROCEDURE TestMemoryStreamReserveShrinkTruncate;
    VAR
        fm : ADTStream.MemoryStream;
        str : Str.STRING;
        b : SYSTEM.BYTE;
        i : INTEGER;
    BEGIN
        str := NIL;
        Assert(fm.Open(0), __LINE__);

        (* Reserve <= capacity is a no-op; Reserve > capacity on empty stream *)
        fm.Reserve(32);
        fm.Reserve(512);
        fm.ToString(str);
        Assert(str^ = '', __LINE__);

        (* Shrink on empty stream from large capacity *)
        fm.Shrink();
        fm.ToString(str);
        Assert(str^ = '', __LINE__);

        (* Write 100 bytes, Reserve larger, then Shrink (hits cap < last re-doubling) *)
        FOR i := 0 TO 99 DO fm.WriteChar(CHR(ORD('a') + (i MOD 26))) END;
        fm.Reserve(512);
        fm.Shrink();
        fm.ToString(str);
        Assert(ArrayOfChar.Length(str^) = 100, __LINE__);
        Assert((str^[0] = 'a') & (str^[99] = CHR(ORD('a') + (99 MOD 26))), __LINE__);

        (* Shrink on stream near capacity (cap <= last + 1 no-op branch) *)
        fm.Close();
        Assert(fm.Open(64), __LINE__);
        FOR i := 0 TO 63 DO fm.WriteChar('X') END;
        fm.Shrink();
        fm.ToString(str);
        Assert((ArrayOfChar.Length(str^) = 64) & (str^[0] = 'X') & (str^[63] = 'X'), __LINE__);

        (* Truncate shorter than last with pos > size clamps pos to size *)
        Assert(fm.Tell() = 64, __LINE__);
        Assert(fm.Truncate(10) = 10, __LINE__);
        Assert(fm.Tell() = 10, __LINE__);
        fm.ToString(str);
        Assert(ArrayOfChar.Length(str^) = 10, __LINE__);

        (* Truncate with pos <= size preserves pos *)
        Assert(fm.Seek(2, ADTStream.SeekSet) = 2, __LINE__);
        Assert(fm.Truncate(5) = 5, __LINE__);
        Assert(fm.Tell() = 2, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'XXXXX', __LINE__);

        (* Truncate extending size updates last and zero-fills new bytes [5..99] *)
        Assert(fm.Truncate(100) = 100, __LINE__);
        Assert(fm.Seek(0, ADTStream.SeekEnd) = 100, __LINE__);
        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'XXXXX', __LINE__);
        Assert(fm.Seek(5, ADTStream.SeekSet) = 5, __LINE__);
        FOR i := 5 TO 99 DO
            Assert(fm.ReadByte(b) & (b = SYSTEM.BYTE(0)), __LINE__);
        END;
        Assert(~fm.ReadByte(b), __LINE__);

        (* Truncate(0) and Truncate(-5) empty the stream to 0 bytes *)
        Assert(fm.Truncate(0) = 0, __LINE__);
        Assert(fm.Tell() = 0, __LINE__);
        Assert(fm.Seek(0, ADTStream.SeekEnd) = 0, __LINE__);
        fm.ToString(str);
        Assert(str^ = '', __LINE__);
        Assert(fm.Truncate(-5) = 0, __LINE__);

        (* Truncate from > 256-byte capacity triggers Shrink and preserves prefix *)
        FOR i := 0 TO 399 DO fm.WriteChar(CHR(ORD('a') + (i MOD 26))) END;
        Assert(fm.Truncate(10) = 10, __LINE__);
        Assert(fm.Tell() = 10, __LINE__);
        fm.ToString(str);
        Assert(str^ = 'abcdefghij', __LINE__);

        fm.Close();
        Str.Dispose(str);
    END TestMemoryStreamReserveShrinkTruncate;

    PROCEDURE TestMemoryStreamSeekAndTell;
    VAR
        fm : ADTStream.MemoryStream;
        str : Str.STRING;
        ch : CHAR;
    BEGIN
        str := NIL;
        Assert(fm.Open(0), __LINE__);

        (* Seek on empty stream clamps to 0 (never -1) *)
        Assert(fm.Seek(5, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.Seek(0, ADTStream.SeekEnd) = 0, __LINE__);
        Assert(fm.Seek(-5, ADTStream.SeekEnd) = 0, __LINE__);

        fm.WriteString('0123456789');
        Assert(fm.Tell() = 10, __LINE__);

        (* SeekSet including clamping past EOF to s.last *)
        Assert(fm.Seek(0, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.ReadChar(ch) & (ch = '0'), __LINE__);
        Assert(fm.Seek(5, ADTStream.SeekSet) = 5, __LINE__);
        Assert(fm.ReadChar(ch) & (ch = '5'), __LINE__);
        Assert(fm.Tell() = 6, __LINE__);
        Assert(fm.Seek(100, ADTStream.SeekSet) = 10, __LINE__);
        Assert(fm.Tell() = 10, __LINE__);

        (* Negative SeekSet clamped to 0 *)
        Assert(fm.Seek(-10, ADTStream.SeekSet) = 0, __LINE__);
        Assert(fm.Tell() = 0, __LINE__);

        (* SeekCur forward, backward, and negative clamping *)
        Assert(fm.Seek(4, ADTStream.SeekCur) = 4, __LINE__);
        Assert(fm.ReadChar(ch) & (ch = '4'), __LINE__);
        Assert(fm.Seek(-2, ADTStream.SeekCur) = 3, __LINE__);
        Assert(fm.ReadChar(ch) & (ch = '3'), __LINE__);
        Assert(fm.Seek(-50, ADTStream.SeekCur) = 0, __LINE__);
        Assert(fm.Tell() = 0, __LINE__);

        (* SeekEnd: offset 0 seeks to EOF (10), negative offset -3 seeks to 7 *)
        Assert(fm.Seek(-3, ADTStream.SeekEnd) = 7, __LINE__);
        Assert(fm.ReadChar(ch) & (ch = '7'), __LINE__);
        Assert(fm.Seek(0, ADTStream.SeekEnd) = 10, __LINE__);
        fm.WriteChar('!');
        fm.ToString(str);
        Assert(str^ = '0123456789!', __LINE__);

        (* Invalid seek mode returns -1 and preserves position *)
        Assert(fm.Seek(0, 99) = -1, __LINE__);
        Assert(fm.Tell() = 11, __LINE__);
        Assert(fm.Seek(0, -1) = -1, __LINE__);
        Assert(fm.Tell() = 11, __LINE__);

        fm.Close();
        Str.Dispose(str);
    END TestMemoryStreamSeekAndTell;

    PROCEDURE TestStreamFormatting;
    VAR
        fm : ADTStream.MemoryStream;
        str : Str.STRING;
        dt : DateTime.DATETIME;
    BEGIN
        str := NIL;
        Assert(fm.Open(0), __LINE__);

        (* FormatString *)
        fm.FormatString("hello", 8, 3, Const.Left + Const.Upper);
        fm.ToString(str);
        Assert(str^ = "HEL     ", __LINE__);
        fm.Close();

        (* FormatInteger *)
        Assert(fm.Open(0), __LINE__);
        fm.FormatInteger(42, 5, Const.Zero + Const.Sign);
        fm.WriteChar(',');
        fm.FormatInteger(-7, 4, Const.Right);
        fm.ToString(str);
        Assert(str^ = "+0042,  -7", __LINE__);
        fm.Close();

        (* FormatReal *)
        Assert(fm.Open(0), __LINE__);
        fm.FormatReal(12.5, 2, 0, Const.Fix);
        fm.ToString(str);
        Assert(str^ = "12.50", __LINE__);
        fm.Close();

        (* FormatCardinal *)
        Assert(fm.Open(0), __LINE__);
        fm.FormatCardinal(255, 16, 0, Const.Alt + Const.Upper);
        fm.WriteChar(',');
        fm.FormatCardinal(10, 2, 0, Const.Alt);
        fm.WriteChar(',');
        fm.FormatCardinal(9, 8, 4, Const.Zero);
        fm.ToString(str);
        Assert(str^ = "0XFF,0b1010,0011", __LINE__);
        fm.Close();

        (* FormatDateTime *)
        Assert(fm.Open(0), __LINE__);
        dt := DateTime.EncodeDateTime(2023, 8, 6, 9, 5, 3, 0);
        fm.FormatDateTime(dt, "%a %y-%m-%d %H:%M:%S");
        fm.ToString(str);
        Assert(str^ = "Sun 2023-08-06 09:05:03", __LINE__);
        fm.Close();

        Str.Dispose(str);
    END TestStreamFormatting;

BEGIN
    Testing.Begin(test, M);

    TestNullStream();
    TestMemoryStreamOpenClose();
    TestMemoryStreamReadWriteAndGrow();
    TestMemoryStreamReserveShrinkTruncate();
    TestMemoryStreamSeekAndTell();
    TestStreamFormatting();

    Testing.End(test);
END Run;

END TestADTStream.
