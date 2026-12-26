MODULE TestInteger;
IN Std IMPORT Testing := O2Testing, Const, Type, Char, S := ArrayOfChar, Integer;

TYPE
    TEST = Testing.TEST;
    BufWriter = RECORD(Type.Stream)
        buf : ARRAY 64 OF CHAR;
        pos : LENGTH;
    END;

CONST
    M = "TestInteger";

PROCEDURE (VAR w : BufWriter) WriteChar*(ch : CHAR);
BEGIN
    IF w.pos < LEN(w.buf) - 1 THEN
        w.buf[w.pos] := ch;
        INC(w.pos);
        w.buf[w.pos] := Char.NUL;
    END;
END WriteChar;

PROCEDURE FormatToBuf(value : HUGEINT; width : LENGTH; flags : SET; VAR out : ARRAY OF CHAR);
VAR w : BufWriter;
BEGIN
    w.pos := 0;
    w.buf[0] := Char.NUL;
    Integer.Format(w, value, width, flags);
    S.Assign(out, w.buf);
END FormatToBuf;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestFormat;
    VAR
        buf : ARRAY 64 OF CHAR;
    BEGIN
        (* Zero with various flags *)
        FormatToBuf(0, 0, {}, buf); Assert(S.Equal(buf, "0"), __LINE__);
        FormatToBuf(0, 0, Const.Sign, buf); Assert(S.Equal(buf, "+0"), __LINE__);
        FormatToBuf(0, 0, Const.Spc, buf); Assert(S.Equal(buf, " 0"), __LINE__);
        FormatToBuf(0, 4, Const.Zero, buf); Assert(S.Equal(buf, "0000"), __LINE__);
        FormatToBuf(0, 4, Const.Sign + Const.Zero, buf); Assert(S.Equal(buf, "+000"), __LINE__);
        FormatToBuf(0, 4, Const.Spc + Const.Zero, buf); Assert(S.Equal(buf, " 000"), __LINE__);

        (* Positive alignment, Sign, Spc, Sign+Spc precedence, Zero, overflow width *)
        FormatToBuf(123, 0, {}, buf); Assert(S.Equal(buf, "123"), __LINE__);
        FormatToBuf(123, 2, {}, buf); Assert(S.Equal(buf, "123"), __LINE__);
        FormatToBuf(123, 5, {}, buf); Assert(S.Equal(buf, "  123"), __LINE__);
        FormatToBuf(123, 5, Const.Right, buf); Assert(S.Equal(buf, "  123"), __LINE__);
        FormatToBuf(123, 5, Const.Left, buf); Assert(S.Equal(buf, "123  "), __LINE__);
        FormatToBuf(123, 5, Const.Center, buf); Assert(S.Equal(buf, " 123 "), __LINE__);
        FormatToBuf(123, 6, Const.Center, buf); Assert(S.Equal(buf, " 123  "), __LINE__);
        FormatToBuf(123, 0, Const.Sign, buf); Assert(S.Equal(buf, "+123"), __LINE__);
        FormatToBuf(123, 0, Const.Spc, buf); Assert(S.Equal(buf, " 123"), __LINE__);
        FormatToBuf(123, 0, Const.Sign + Const.Spc, buf); Assert(S.Equal(buf, "+123"), __LINE__);
        FormatToBuf(123, 5, Const.Zero, buf); Assert(S.Equal(buf, "00123"), __LINE__);
        FormatToBuf(123, 6, Const.Sign + Const.Zero, buf); Assert(S.Equal(buf, "+00123"), __LINE__);
        FormatToBuf(123, 6, Const.Spc + Const.Zero, buf); Assert(S.Equal(buf, " 00123"), __LINE__);

        (* Negative alignment, Zero, Sign/Spc ignored for negative *)
        FormatToBuf(-123, 0, {}, buf); Assert(S.Equal(buf, "-123"), __LINE__);
        FormatToBuf(-123, 2, {}, buf); Assert(S.Equal(buf, "-123"), __LINE__);
        FormatToBuf(-123, 6, {}, buf); Assert(S.Equal(buf, "  -123"), __LINE__);
        FormatToBuf(-123, 6, Const.Right, buf); Assert(S.Equal(buf, "  -123"), __LINE__);
        FormatToBuf(-123, 6, Const.Left, buf); Assert(S.Equal(buf, "-123  "), __LINE__);
        FormatToBuf(-123, 6, Const.Center, buf); Assert(S.Equal(buf, " -123 "), __LINE__);
        FormatToBuf(-123, 7, Const.Center, buf); Assert(S.Equal(buf, " -123  "), __LINE__);
        FormatToBuf(-123, 6, Const.Zero, buf); Assert(S.Equal(buf, "-00123"), __LINE__);
        FormatToBuf(-123, 0, Const.Sign + Const.Spc, buf); Assert(S.Equal(buf, "-123"), __LINE__);

        (* MAX(HUGEINT) and MIN(HUGEINT) boundaries *)
        FormatToBuf(MAX(HUGEINT), 0, {}, buf);
        Assert(S.Equal(buf, "9223372036854775807"), __LINE__);
        FormatToBuf(MAX(HUGEINT), 0, Const.Sign, buf);
        Assert(S.Equal(buf, "+9223372036854775807"), __LINE__);
        FormatToBuf(MIN(HUGEINT), 0, {}, buf);
        Assert(S.Equal(buf, "-9223372036854775808"), __LINE__);
        FormatToBuf(MIN(HUGEINT), 22, {}, buf);
        Assert(S.Equal(buf, "  -9223372036854775808"), __LINE__);
        FormatToBuf(MIN(HUGEINT), 22, Const.Zero, buf);
        Assert(S.Equal(buf, "-009223372036854775808"), __LINE__);
    END TestFormat;

    PROCEDURE TestFromStringAndSubString;
    VAR
        value : HUGEINT;
        nonNul : ARRAY 4 OF CHAR;
        buf : ARRAY 64 OF CHAR;
    BEGIN
        (* FromString invalid inputs *)
        Assert(~Integer.FromString(value, ""), __LINE__);
        Assert(~Integer.FromString(value, "-"), __LINE__);
        Assert(~Integer.FromString(value, "+"), __LINE__);
        Assert(~Integer.FromString(value, "--1"), __LINE__);
        Assert(~Integer.FromString(value, "++1"), __LINE__);
        Assert(~Integer.FromString(value, "+-1"), __LINE__);
        Assert(~Integer.FromString(value, "-+1"), __LINE__);
        Assert(~Integer.FromString(value, "1-2"), __LINE__);
        Assert(~Integer.FromString(value, "1+2"), __LINE__);
        Assert(~Integer.FromString(value, "abc"), __LINE__);
        Assert(~Integer.FromString(value, " 1"), __LINE__);
        Assert(~Integer.FromString(value, "123 "), __LINE__);

        (* FromString valid values including zeros, signs, and leading zeros *)
        Assert(Integer.FromString(value, "0") & (value = 0), __LINE__);
        Assert(Integer.FromString(value, "+0") & (value = 0), __LINE__);
        Assert(Integer.FromString(value, "-0") & (value = 0), __LINE__);
        Assert(Integer.FromString(value, "0000") & (value = 0), __LINE__);
        Assert(Integer.FromString(value, "-0000") & (value = 0), __LINE__);
        Assert(Integer.FromString(value, "1") & (value = 1), __LINE__);
        Assert(Integer.FromString(value, "9") & (value = 9), __LINE__);
        Assert(Integer.FromString(value, "123") & (value = 123), __LINE__);
        Assert(Integer.FromString(value, "+123") & (value = 123), __LINE__);
        Assert(Integer.FromString(value, "-123") & (value = -123), __LINE__);
        Assert(Integer.FromString(value, "+00042") & (value = 42), __LINE__);
        Assert(Integer.FromString(value, "-00042") & (value = -42), __LINE__);

        (* 64-bit MAX / MIN boundaries and overflows *)
        Assert(Integer.FromString(value, "9223372036854775807") & (value = MAX(HUGEINT)), __LINE__);
        Assert(Integer.FromString(value, "+9223372036854775807") & (value = MAX(HUGEINT)), __LINE__);
        Assert(~Integer.FromString(value, "9223372036854775808"), __LINE__);
        Assert(~Integer.FromString(value, "+9223372036854775808"), __LINE__);
        Assert(~Integer.FromString(value, "99999999999999999999"), __LINE__);
        Assert(Integer.FromString(value, "-9223372036854775808") & (value = MIN(HUGEINT)), __LINE__);
        Assert(~Integer.FromString(value, "-9223372036854775809"), __LINE__);
        Assert(~Integer.FromString(value, "-99999999999999999999"), __LINE__);

        (* Non-NUL-terminated buffer *)
        nonNul[0] := '-'; nonNul[1] := '1'; nonNul[2] := '2'; nonNul[3] := '3';
        Assert(Integer.FromString(value, nonNul) & (value = -123), __LINE__);

        (* FromSubString *)
        Assert(Integer.FromSubString(value, " 123 ", 1, 3) & (value = 123), __LINE__);
        Assert(Integer.FromSubString(value, "x-456y", 1, 4) & (value = -456), __LINE__);
        Assert(Integer.FromSubString(value, "x+789y", 1, 4) & (value = 789), __LINE__);
        Assert(~Integer.FromSubString(value, " 12. ", 1, 3), __LINE__);
        Assert(~Integer.FromSubString(value, "-123", 0, 1), __LINE__);
        Assert(~Integer.FromSubString(value, "+123", 0, 1), __LINE__);
        (* length < 0 converts rest of string from start *)
        Assert(Integer.FromSubString(value, " -456", 1, -1) & (value = -456), __LINE__);
        Assert(Integer.FromSubString(value, "x+789", 1, -1) & (value = 789), __LINE__);
        Assert(Integer.FromSubString(value, nonNul, 1, -1) & (value = 123), __LINE__);
        Assert(~Integer.FromSubString(value, "", 0, -1), __LINE__);
        Assert(~Integer.FromSubString(value, "123", 3, -1), __LINE__);

        Assert(~Integer.FromSubString(value, "123", 0, 0), __LINE__);
        Assert(~Integer.FromSubString(value, "123", -1, 2), __LINE__);
        Assert(~Integer.FromSubString(value, "123", 10, 1), __LINE__);
        (* Non-NUL-terminated buffer with start + length > LEN(str) returns FALSE *)
        Assert(~Integer.FromSubString(value, nonNul, 1, 5), __LINE__);
        (* Early NUL before length reached *)
        Assert(~Integer.FromSubString(value, "12", 0, 3), __LINE__);

        (* Format -> FromString round-trips *)
        FormatToBuf(0, 0, {}, buf);
        Assert(Integer.FromString(value, buf) & (value = 0), __LINE__);
        FormatToBuf(123456789012345, 0, Const.Sign, buf);
        Assert(Integer.FromString(value, buf) & (value = 123456789012345), __LINE__);
        FormatToBuf(-123456789012345, 0, {}, buf);
        Assert(Integer.FromString(value, buf) & (value = -123456789012345), __LINE__);
        FormatToBuf(MAX(HUGEINT), 0, {}, buf);
        Assert(Integer.FromString(value, buf) & (value = MAX(HUGEINT)), __LINE__);
        FormatToBuf(MIN(HUGEINT), 0, {}, buf);
        Assert(Integer.FromString(value, buf) & (value = MIN(HUGEINT)), __LINE__);
    END TestFromStringAndSubString;

BEGIN
    Testing.Begin(test, M);

    TestFormat();
    TestFromStringAndSubString();

    Testing.End(test);
END Run;

END TestInteger.
