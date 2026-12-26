MODULE TestCardinal;
IN Std IMPORT Testing := O2Testing, Const, Type, Char, S := ArrayOfChar, Cardinal;

TYPE
    TEST = Testing.TEST;
    BufWriter = RECORD(Type.Stream)
        buf : ARRAY 80 OF CHAR;
        pos : LENGTH;
    END;

CONST
    M = "TestCardinal";

PROCEDURE (VAR w : BufWriter) WriteChar*(ch : CHAR);
BEGIN
    IF w.pos < LEN(w.buf) - 1 THEN
        w.buf[w.pos] := ch;
        INC(w.pos);
        w.buf[w.pos] := Char.NUL;
    END;
END WriteChar;

PROCEDURE FormatToBuf(value : HUGECARD; base, width : INTEGER; flags : SET; VAR out : ARRAY OF CHAR);
VAR w : BufWriter;
BEGIN
    w.pos := 0;
    w.buf[0] := Char.NUL;
    Cardinal.Format(w, value, base, width, flags);
    S.Assign(out, w.buf);
END FormatToBuf;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestRandom;
    VAR
        savedSeed, r1, r2, r3, v, maxVal : HUGECARD;
        i : INTEGER;
        saw0, saw1 : BOOLEAN;
    BEGIN
        savedSeed := Cardinal.randomSeed;

        (* Exact splitmix64 vectors starting from seed = 0 *)
        Cardinal.randomSeed := 0;
        r1 := Cardinal.Random();
        r2 := Cardinal.Random();
        r3 := Cardinal.Random();
        Assert(r1 = HUGECARD(0E220A8397B1DCDAFH), __LINE__);
        Assert(r2 = HUGECARD(06E789E6AA1B965F4H), __LINE__);
        Assert(r3 = HUGECARD(006C45D188009454FH), __LINE__);
        Assert(Cardinal.randomSeed = HUGECARD(0DAA66D2C7DDF743FH), __LINE__);

        (* Deterministic replay from same seed *)
        Cardinal.randomSeed := 0;
        Assert(Cardinal.Random() = r1, __LINE__);
        Assert(Cardinal.Random() = r2, __LINE__);

        (* RandomRange(0) always returns 0 *)
        FOR i := 0 TO 9 DO
            Assert(Cardinal.RandomRange(0) = 0, __LINE__);
        END;

        (* RandomRange(1) stays in {0, 1} and produces both values *)
        saw0 := FALSE; saw1 := FALSE;
        FOR i := 0 TO 31 DO
            v := Cardinal.RandomRange(1);
            Assert(v <= 1, __LINE__);
            IF v = 0 THEN saw0 := TRUE ELSE saw1 := TRUE END;
        END;
        Assert(saw0 & saw1, __LINE__);

        (* RandomRange across U8, U16, U32, >U32, and MAX(UNSIGNED64) bounds *)
        FOR i := 0 TO 15 DO
            Assert(Cardinal.RandomRange(10) <= 10, __LINE__);
            Assert(Cardinal.RandomRange(1000) <= 1000, __LINE__);
            Assert(Cardinal.RandomRange(100000) <= 100000, __LINE__);
            maxVal := HUGECARD(1000000000000);
            Assert(Cardinal.RandomRange(maxVal) <= maxVal, __LINE__);
        END;

        (* Verify U8 (-56), U16 (-48), U32 (-32), and U64 (0) shift branches *)
        Cardinal.randomSeed := 0;
        Assert(Cardinal.RandomRange(MAX(UNSIGNED8)) = 0E2H, __LINE__);
        Cardinal.randomSeed := 0;
        Assert(Cardinal.RandomRange(MAX(UNSIGNED16)) = 0E220H, __LINE__);
        Cardinal.randomSeed := 0;
        Assert(Cardinal.RandomRange(MAX(UNSIGNED32)) = HUGECARD(0E220A839H), __LINE__);
        Cardinal.randomSeed := 0;
        Assert(Cardinal.RandomRange(MAX(UNSIGNED64)) = r1, __LINE__);

        Cardinal.randomSeed := savedSeed;
    END TestRandom;

    PROCEDURE TestFormat;
    VAR
        buf : ARRAY 80 OF CHAR;
    BEGIN
        (* Invalid bases (< 2 or > 16) produce empty output *)
        FormatToBuf(42, 0, 0, {}, buf); Assert(S.Equal(buf, ""), __LINE__);
        FormatToBuf(42, 1, 0, {}, buf); Assert(S.Equal(buf, ""), __LINE__);
        FormatToBuf(42, -10, 0, {}, buf); Assert(S.Equal(buf, ""), __LINE__);
        FormatToBuf(42, 17, 0, {}, buf); Assert(S.Equal(buf, ""), __LINE__);

        (* Value 0 in bases 2, 8, 10, 16 *)
        FormatToBuf(0, 2, 0, {}, buf); Assert(S.Equal(buf, "0"), __LINE__);
        FormatToBuf(0, 8, 0, {}, buf); Assert(S.Equal(buf, "0"), __LINE__);
        FormatToBuf(0, 10, 0, {}, buf); Assert(S.Equal(buf, "0"), __LINE__);
        FormatToBuf(0, 16, 0, {}, buf); Assert(S.Equal(buf, "0"), __LINE__);
        FormatToBuf(0, 16, 4, Const.Alt + Const.Zero, buf); Assert(S.Equal(buf, "0x00"), __LINE__);

        (* Alignment flags: Right (default), Left, Center (even & odd), overflow width *)
        FormatToBuf(123, 10, 0, {}, buf); Assert(S.Equal(buf, "123"), __LINE__);
        FormatToBuf(123, 10, 2, {}, buf); Assert(S.Equal(buf, "123"), __LINE__);
        FormatToBuf(123, 10, 5, {}, buf); Assert(S.Equal(buf, "  123"), __LINE__);
        FormatToBuf(123, 10, 5, Const.Right, buf); Assert(S.Equal(buf, "  123"), __LINE__);
        FormatToBuf(123, 10, 5, Const.Left, buf); Assert(S.Equal(buf, "123  "), __LINE__);
        FormatToBuf(123, 10, 5, Const.Center, buf); Assert(S.Equal(buf, " 123 "), __LINE__);
        FormatToBuf(123, 10, 6, Const.Center, buf); Assert(S.Equal(buf, " 123  "), __LINE__);
        FormatToBuf(123, 10, 5, Const.Zero, buf); Assert(S.Equal(buf, "00123"), __LINE__);

        (* Alt & Upper prefixes for base 2, 8, 16 *)
        FormatToBuf(5, 2, 0, {}, buf); Assert(S.Equal(buf, "101"), __LINE__);
        FormatToBuf(5, 2, 0, Const.Alt, buf); Assert(S.Equal(buf, "0b101"), __LINE__);
        FormatToBuf(5, 2, 6, Const.Alt + Const.Zero, buf); Assert(S.Equal(buf, "0b0101"), __LINE__);
        FormatToBuf(9, 8, 0, Const.Alt, buf); Assert(S.Equal(buf, "0o11"), __LINE__);
        FormatToBuf(9, 8, 6, Const.Alt + Const.Zero, buf); Assert(S.Equal(buf, "0o0011"), __LINE__);
        FormatToBuf(255, 16, 0, {}, buf); Assert(S.Equal(buf, "ff"), __LINE__);
        FormatToBuf(255, 16, 0, Const.Upper, buf); Assert(S.Equal(buf, "FF"), __LINE__);
        FormatToBuf(255, 16, 0, Const.Alt, buf); Assert(S.Equal(buf, "0xff"), __LINE__);
        FormatToBuf(255, 16, 0, Const.Alt + Const.Upper, buf); Assert(S.Equal(buf, "0XFF"), __LINE__);
        FormatToBuf(255, 16, 6, Const.Alt + Const.Zero, buf); Assert(S.Equal(buf, "0x00ff"), __LINE__);
        FormatToBuf(255, 16, 6, Const.Alt + Const.Upper + Const.Zero, buf); Assert(S.Equal(buf, "0X00FF"), __LINE__);

        (* Alt flag on base 10 omits prefix and still formats digits *)
        FormatToBuf(42, 10, 4, Const.Alt, buf); Assert(S.Equal(buf, "  42"), __LINE__);
        FormatToBuf(42, 10, 4, Const.Alt + Const.Zero, buf); Assert(S.Equal(buf, "0042"), __LINE__);

        (* Other valid bases (3, 12) *)
        FormatToBuf(10, 3, 0, {}, buf); Assert(S.Equal(buf, "101"), __LINE__);
        FormatToBuf(11, 12, 0, {}, buf); Assert(S.Equal(buf, "b"), __LINE__);
        FormatToBuf(11, 12, 0, Const.Upper, buf); Assert(S.Equal(buf, "B"), __LINE__);

        (* MAX(HUGECARD) in bases 10, 16, 8, and 2 (64 bits) *)
        FormatToBuf(MAX(HUGECARD), 10, 0, {}, buf);
        Assert(S.Equal(buf, "18446744073709551615"), __LINE__);
        FormatToBuf(MAX(HUGECARD), 16, 0, {}, buf);
        Assert(S.Equal(buf, "ffffffffffffffff"), __LINE__);
        FormatToBuf(MAX(HUGECARD), 16, 0, Const.Upper, buf);
        Assert(S.Equal(buf, "FFFFFFFFFFFFFFFF"), __LINE__);
        FormatToBuf(MAX(HUGECARD), 8, 0, {}, buf);
        Assert(S.Equal(buf, "1777777777777777777777"), __LINE__);
        FormatToBuf(MAX(HUGECARD), 2, 0, {}, buf);
        Assert(S.Equal(buf, "1111111111111111111111111111111111111111111111111111111111111111"), __LINE__);
    END TestFormat;

    PROCEDURE TestFromStringAndSubString;
    VAR
        value : HUGECARD;
        nonNul : ARRAY 3 OF CHAR;
        buf : ARRAY 80 OF CHAR;
    BEGIN
        (* Base 10 *)
        Assert(Cardinal.FromString(value, "0", 10) & (value = 0), __LINE__);
        Assert(Cardinal.FromString(value, "1", 10) & (value = 1), __LINE__);
        Assert(Cardinal.FromString(value, "9", 10) & (value = 9), __LINE__);
        Assert(Cardinal.FromString(value, "000042", 10) & (value = 42), __LINE__);
        Assert(Cardinal.FromString(value, "18446744073709551615", 10) & (value = MAX(HUGECARD)), __LINE__);
        Assert(~Cardinal.FromString(value, "18446744073709551616", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "18446744073709551620", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "99999999999999999999", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "-", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "+1", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "12.3", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "abc", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "A", 10), __LINE__);
        Assert(~Cardinal.FromString(value, "F", 10), __LINE__);

        (* Base 2 (binary) *)
        Assert(Cardinal.FromString(value, "0", 2) & (value = 0), __LINE__);
        Assert(Cardinal.FromString(value, "1", 2) & (value = 1), __LINE__);
        Assert(Cardinal.FromString(value, "101010", 2) & (value = 42), __LINE__);
        Assert(Cardinal.FromString(value, "1111111111111111111111111111111111111111111111111111111111111111", 2) &
               (value = MAX(HUGECARD)), __LINE__);
        Assert(~Cardinal.FromString(value, "11111111111111111111111111111111111111111111111111111111111111111", 2), __LINE__);
        Assert(~Cardinal.FromString(value, "102", 2), __LINE__);

        (* Base 8 (octal) *)
        Assert(Cardinal.FromString(value, "0", 8) & (value = 0), __LINE__);
        Assert(Cardinal.FromString(value, "77", 8) & (value = 63), __LINE__);
        Assert(Cardinal.FromString(value, "1777777777777777777777", 8) & (value = MAX(HUGECARD)), __LINE__);
        Assert(~Cardinal.FromString(value, "2000000000000000000000", 8), __LINE__);
        Assert(~Cardinal.FromString(value, "78", 8), __LINE__);

        (* Base 16 (hex) *)
        Assert(Cardinal.FromString(value, "0", 16) & (value = 0), __LINE__);
        Assert(Cardinal.FromString(value, "A", 16) & (value = 0AH), __LINE__);
        Assert(Cardinal.FromString(value, "F", 16) & (value = 0FH), __LINE__);
        Assert(Cardinal.FromString(value, "abc", 16) & (value = 0ABCH), __LINE__);
        Assert(Cardinal.FromString(value, "ABC", 16) & (value = 0ABCH), __LINE__);
        Assert(Cardinal.FromString(value, "0123456789abcdef", 16) & (value = HUGECARD(0123456789ABCDEFH)), __LINE__);
        Assert(Cardinal.FromString(value, "0FFFFFFFFFFFFFFFF", 16) & (value = MAX(HUGECARD)), __LINE__);
        Assert(~Cardinal.FromString(value, "1FFFFFFFFFFFFFFFF", 16), __LINE__);
        Assert(~Cardinal.FromString(value, "10000000000000000", 16), __LINE__);
        Assert(~Cardinal.FromString(value, "g", 16), __LINE__);
        Assert(~Cardinal.FromString(value, "1Z", 16), __LINE__);

        (* Invalid bases *)
        Assert(~Cardinal.FromString(value, "1", 0), __LINE__);
        Assert(~Cardinal.FromString(value, "1", 1), __LINE__);
        Assert(~Cardinal.FromString(value, "1", 3), __LINE__);
        Assert(~Cardinal.FromString(value, "1", 9), __LINE__);
        Assert(~Cardinal.FromString(value, "1", 17), __LINE__);
        Assert(~Cardinal.FromString(value, "1", -10), __LINE__);

        (* Non-NUL-terminated buffer *)
        nonNul[0] := '1'; nonNul[1] := '2'; nonNul[2] := '3';
        Assert(Cardinal.FromString(value, nonNul, 10) & (value = 123), __LINE__);

        (* FromSubString valid and error cases *)
        Assert(Cardinal.FromSubString(value, " 123", 10, 1, 3) & (value = 123), __LINE__);
        Assert(Cardinal.FromSubString(value, " 123 ", 10, 1, 3) & (value = 123), __LINE__);
        Assert(Cardinal.FromSubString(value, "91238", 10, 1, 3) & (value = 123), __LINE__);
        Assert(Cardinal.FromSubString(value, "0xDEAD!", 16, 2, 4) & (value = 0DEADH), __LINE__);
        Assert(Cardinal.FromSubString(value, "0b10110x", 2, 2, 5) & (value = 22), __LINE__);
        Assert(Cardinal.FromSubString(value, "0o755!", 8, 2, 3) & (value = 493), __LINE__);

        (* length < 0 converts rest of string from start *)
        Assert(Cardinal.FromSubString(value, " 123", 10, 1, -1) & (value = 123), __LINE__);
        Assert(Cardinal.FromSubString(value, "0xDEAD", 16, 2, -1) & (value = 0DEADH), __LINE__);
        Assert(Cardinal.FromSubString(value, nonNul, 10, 1, -1) & (value = 23), __LINE__);
        Assert(~Cardinal.FromSubString(value, "", 10, 0, -1), __LINE__);
        Assert(~Cardinal.FromSubString(value, "123", 10, 3, -1), __LINE__);

        Assert(~Cardinal.FromSubString(value, "123", 10, 0, 0), __LINE__);
        Assert(~Cardinal.FromSubString(value, "123", 10, -1, 2), __LINE__);
        Assert(~Cardinal.FromSubString(value, "123", 10, 10, 1), __LINE__);
        (* Non-NUL-terminated buffer with start + length > LEN(str) returns FALSE *)
        Assert(~Cardinal.FromSubString(value, nonNul, 10, 1, 5), __LINE__);
        (* Early NUL before length reached *)
        Assert(~Cardinal.FromSubString(value, "12", 10, 0, 3), __LINE__);
        Assert(~Cardinal.FromSubString(value, "12 3", 10, 0, 4), __LINE__);

        (* Format -> FromString round-trips across all 4 bases *)
        FormatToBuf(HUGECARD(0DEADBEEFCAFEBABEH), 2, 0, {}, buf);
        Assert(Cardinal.FromString(value, buf, 2) & (value = HUGECARD(0DEADBEEFCAFEBABEH)), __LINE__);
        FormatToBuf(HUGECARD(0DEADBEEFCAFEBABEH), 8, 0, {}, buf);
        Assert(Cardinal.FromString(value, buf, 8) & (value = HUGECARD(0DEADBEEFCAFEBABEH)), __LINE__);
        FormatToBuf(HUGECARD(0DEADBEEFCAFEBABEH), 10, 0, {}, buf);
        Assert(Cardinal.FromString(value, buf, 10) & (value = HUGECARD(0DEADBEEFCAFEBABEH)), __LINE__);
        FormatToBuf(HUGECARD(0DEADBEEFCAFEBABEH), 16, 0, Const.Upper, buf);
        Assert(Cardinal.FromString(value, buf, 16) & (value = HUGECARD(0DEADBEEFCAFEBABEH)), __LINE__);
    END TestFromStringAndSubString;

BEGIN
    Testing.Begin(test, M);

    TestRandom();
    TestFormat();
    TestFromStringAndSubString();

    Testing.End(test);
END Run;

END TestCardinal.
