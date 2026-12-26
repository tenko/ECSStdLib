MODULE TestString;
IMPORT Testing := O2Testing IN Std;
IN Std IMPORT Const, Config, Char, S := ArrayOfChar, Str := String, DateTime;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestString";

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestReserveAssignNewSDupDispose;
    VAR
        str, dst, ref : Str.STRING;
    BEGIN
        str := NIL; dst := NIL; ref := NIL;

        (* Reserve on NIL with capacity < 1 clamps to 1 *)
        Str.Reserve(str, 0, FALSE);
        Assert((str # NIL) & (LEN(str^) = 2) & (str^[0] = Char.NUL), __LINE__);
        Str.Dispose(str);
        Assert(str = NIL, __LINE__);

        (* Dispose on NIL is a safe no-op *)
        Str.Dispose(str);
        Assert(str = NIL, __LINE__);

        (* Reserve with negative capacity, Copy = TRUE growth, no-op when large enough, Copy = FALSE growth *)
        Str.Reserve(str, -5, TRUE);
        Assert((str # NIL) & (LEN(str^) = 2) & (str^[0] = Char.NUL), __LINE__);
        Str.Assign(str, "hi");
        Str.Reserve(str, 20, TRUE);
        Assert((LEN(str^) >= 21) & (str^ = "hi"), __LINE__);
        Str.Reserve(str, 5, TRUE);
        Assert((LEN(str^) >= 21) & (str^ = "hi"), __LINE__);
        Str.Reserve(str, 40, FALSE);
        Assert((LEN(str^) >= 41) & (str^[0] = Char.NUL) & (str^[40] = Char.NUL), __LINE__);

        (* Assign *)
        Str.Assign(str, "abcde");
        Assert(S.Length(str^) = 5, __LINE__);
        Assert((str^[0] = "a") & (str^[1] = "b") & (str^[2] = "c") &
               (str^[3] = "d") & (str^[4] = "e") & (str^[5] = Char.NUL), __LINE__);
        Str.Assign(str, "");
        Assert(S.Length(str^) = 0, __LINE__);
        Assert(str^[0] = Char.NUL, __LINE__);
        Str.Dispose(str);

        (* New *)
        str := Str.New("hello");
        Assert((str # NIL) & (str^ = "hello"), __LINE__);
        Str.Dispose(str);
        str := Str.New("");
        Assert((str # NIL) & (str^ = ""), __LINE__);
        Str.Dispose(str);

        (* S assigns to NIL and reuses existing string, returning same reference *)
        ref := Str.S(str, "first");
        Assert((ref = str) & (str^ = "first"), __LINE__);
        ref := Str.S(str, "second longer string");
        Assert((ref = str) & (str^ = "second longer string"), __LINE__);

        (* Duplicate non-NIL makes an independent deep copy *)
        Str.Duplicate(dst, str);
        Assert((dst # NIL) & (dst # str) & (dst^ = "second longer string"), __LINE__);
        Str.Assign(str, "changed");
        Assert(dst^ = "second longer string", __LINE__);
        Str.Dispose(dst);

        (* Duplicate NIL disposes existing dst and sets dst to NIL *)
        Str.Duplicate(dst, NIL);
        Assert(dst = NIL, __LINE__);
        Str.Assign(dst, "to-be-disposed");
        Str.Duplicate(dst, NIL);
        Assert(dst = NIL, __LINE__);

        Str.Dispose(str);
    END TestReserveAssignNewSDupDispose;

    PROCEDURE TestAppendAndLn;
    VAR
        str : Str.STRING;
        n : LENGTH;
    BEGIN
        str := NIL;

        (* AppendChar on NIL *)
        Str.AppendChar(str, "x");
        Assert((str # NIL) & (str^ = "x"), __LINE__);
        Str.Dispose(str);

        (* AppendChar on empty string *)
        Str.Assign(str, "");
        Str.AppendChar(str, Char.NUL);
        Assert((S.Length(str^) = 0) & (str^[0] = Char.NUL), __LINE__);
        Str.AppendChar(str, "a");
        Assert((S.Length(str^) = 1) & (str^[0] = "a") & (str^[1] = Char.NUL), __LINE__);
        Str.AppendChar(str, "b");
        Assert((S.Length(str^) = 2) & (str^[0] = "a") & (str^[1] = "b") & (str^[2] = Char.NUL), __LINE__);
        Str.Dispose(str);

        (* Append on NIL and growing *)
        Str.Append(str, "abc");
        Assert((str # NIL) & (S.Length(str^) = 3) & (str^ = "abc"), __LINE__);
        Str.Append(str, "");
        Assert((S.Length(str^) = 3) & (str^ = "abc"), __LINE__);
        Str.Append(str, "123");
        Assert((S.Length(str^) = 6) & (str^ = "abc123"), __LINE__);
        Str.Dispose(str);

        (* Ln on NIL and on non-empty string *)
        Str.Ln(str);
        Assert(str # NIL, __LINE__);
        Assert(str^[0] = Config.NL[0], __LINE__);
        IF Config.NL[1] # 00X THEN
            Assert((S.Length(str^) = 2) & (str^[1] = Config.NL[1]), __LINE__);
        ELSE
            Assert(S.Length(str^) = 1, __LINE__);
        END;

        Str.Assign(str, "line");
        Str.Ln(str);
        n := S.Length(str^);
        Assert(S.StartsWith(str^, "line"), __LINE__);
        Assert(str^[4] = Config.NL[0], __LINE__);
        IF Config.NL[1] # 00X THEN
            Assert((n = 6) & (str^[5] = Config.NL[1]), __LINE__);
        ELSE
            Assert(n = 5, __LINE__);
        END;

        Str.Dispose(str);
    END TestAppendAndLn;

    PROCEDURE TestExtractInsertReplace;
    VAR
        str, dst : Str.STRING;
    BEGIN
        str := NIL; dst := NIL;

        (* Extract *)
        Str.Assign(str, "abcde");
        Str.Extract(dst, str^, 0, 3);
        Assert((S.Length(dst^) = 3) & (dst^ = "abc"), __LINE__);
        Str.Extract(dst, str^, 2, 3);
        Assert((S.Length(dst^) = 3) & (dst^ = "cde"), __LINE__);
        Str.Extract(dst, str^, 3, 10);
        Assert((S.Length(dst^) = 2) & (dst^ = "de"), __LINE__);
        Str.Extract(dst, str^, 2, 0);
        Assert((S.Length(dst^) = 0) & (dst^[0] = Char.NUL), __LINE__);
        Str.Extract(dst, str^, 5, 3);
        Assert((S.Length(dst^) = 0) & (dst^[0] = Char.NUL), __LINE__);
        Str.Assign(str, "");
        Str.Extract(dst, str^, 0, 3);
        Assert(S.Length(dst^) = 0, __LINE__);
        Str.Dispose(dst);
        Str.Dispose(str);

        (* Insert on NIL, empty, start < 0, start = 0, middle, end, start > n *)
        Str.Insert(str, "abc", 0);
        Assert((str # NIL) & (str^ = "abc"), __LINE__);

        Str.Insert(str, "", 1);
        Assert(str^ = "abc", __LINE__);

        Str.Insert(str, "X", -5);
        Assert(str^ = "Xabc", __LINE__);

        Str.Insert(str, "12", 2);
        Assert(str^ = "Xa12bc", __LINE__);

        Str.Insert(str, "!", 6);
        Assert(str^ = "Xa12bc!", __LINE__);

        (* start > n is a no-op *)
        Str.Insert(str, "NO", 20);
        Assert(str^ = "Xa12bc!", __LINE__);

        Str.Assign(str, "abc");
        Str.Insert(str, " ", 0);
        Assert((S.Length(str^) = 4) & (str^ = " abc"), __LINE__);
        Str.Dispose(str);

        (* Replace on NIL is a no-op *)
        Str.Replace(str, "a", "b", 0);
        Assert(str = NIL, __LINE__);

        (* Replace with empty old is a no-op *)
        Str.Assign(str, "abc");
        Str.Replace(str, "", "X", 0);
        Assert(str^ = "abc", __LINE__);

        (* Replace equal length, shorter, empty new, longer (resize), start > 0, not found *)
        Str.Assign(str, "abc");
        Str.Replace(str, "b", "d", 0);
        Assert(str^ = "adc", __LINE__);

        Str.Assign(str, "abcd");
        Str.Replace(str, "cd", "ef", 1);
        Assert(str^ = "abef", __LINE__);

        Str.Assign(str, "abcde");
        Str.Replace(str, "bcd", "X", 0);
        Assert(str^ = "aXe", __LINE__);

        Str.Assign(str, "abcde");
        Str.Replace(str, "bcd", "", 0);
        Assert(str^ = "ae", __LINE__);

        Str.Assign(str, "abc");
        Str.Replace(str, "b", "1234567890", 0);
        Assert(str^ = "a1234567890c", __LINE__);

        Str.Assign(str, "ab_ab_ab");
        Str.Replace(str, "ab", "XY", 2);
        Assert(str^ = "ab_XY_ab", __LINE__);

        Str.Assign(str, "abc");
        Str.Replace(str, "def", "abc", 0);
        Assert(str^ = "abc", __LINE__);

        Str.Assign(str, "abc");
        Str.Replace(str, "a", "Z", 1);
        Assert(str^ = "abc", __LINE__);

        Str.Dispose(str);
    END TestExtractInsertReplace;

    PROCEDURE TestCompareEqualHash;
    VAR
        a, b, c, empty1, empty2 : Str.STRING;
    BEGIN
        a := Str.New("abc");
        b := Str.New("abc");
        c := Str.New("abd");
        empty1 := Str.New("");
        empty2 := Str.New("");

        (* Compare *)
        Assert(Str.Compare(a, b) = 0, __LINE__);
        Assert(Str.Compare(a, c) = -1, __LINE__);
        Assert(Str.Compare(c, a) = 1, __LINE__);
        Assert(Str.Compare(empty1, empty2) = 0, __LINE__);
        Assert(Str.Compare(empty1, a) = -1, __LINE__);
        Assert(Str.Compare(a, empty1) = 1, __LINE__);

        (* Equal *)
        Assert(Str.Equal(a, b), __LINE__);
        Assert(~Str.Equal(a, c), __LINE__);
        Assert(~Str.Equal(a, empty1), __LINE__);
        Assert(Str.Equal(empty1, empty2), __LINE__);

        (* Hash *)
        Assert(Str.Hash(a) = S.Hash(a^), __LINE__);
        Assert(Str.Hash(empty1) = S.Hash(empty1^), __LINE__);
        Assert(Str.Hash(a) = Str.Hash(b), __LINE__);
        Assert(Str.Hash(a) # Str.Hash(c), __LINE__);

        Str.Dispose(a); Str.Dispose(b); Str.Dispose(c);
        Str.Dispose(empty1); Str.Dispose(empty2);
    END TestCompareEqualHash;

    PROCEDURE TestFormatting;
    VAR
        str : Str.STRING;
        d : DateTime.DATETIME;
    BEGIN
        str := NIL;

        (* Format* on NIL dst allocates and formats *)
        Str.FormatString(str, "hi", 4, 0, Const.Right);
        Assert((str # NIL) & (str^ = "  hi"), __LINE__);
        Str.Dispose(str);

        Str.FormatInteger(str, 42, 4, Const.Zero);
        Assert((str # NIL) & (str^ = "0042"), __LINE__);
        Str.Dispose(str);

        Str.FormatReal(str, 3.25, 2, 0, Const.Fix);
        Assert((str # NIL) & (str^ = "3.25"), __LINE__);
        Str.Dispose(str);

        Str.FormatCardinal(str, 255, 16, 0, Const.Alt + Const.Upper);
        Assert((str # NIL) & (str^ = "0XFF"), __LINE__);
        Str.Dispose(str);

        d := DateTime.EncodeDate(2020, 5, 6);
        Str.FormatDateTime(str, d, "%y-%m-%d");
        Assert((str # NIL) & (str^ = "2020-05-06"), __LINE__);

        (* Appending via Format* onto non-empty dst *)
        Str.Assign(str, "n=");
        Str.FormatInteger(str, 7, 0, {});
        Str.Append(str, " r=");
        Str.FormatReal(str, -1.5, 1, 0, Const.Fix);
        Assert(str^ = "n=7 r=-1.5", __LINE__);

        (* String formatting *)
        Str.Assign(str, ""); Str.FormatString(str, "abc", 0, 0, {}); Assert(str^ = "abc", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 0, 2, {}); Assert(str^ = "ab", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 4, 0, {}); Assert(str^ = "abc ", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 4, 2, {}); Assert(str^ = "ab  ", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 4, 0, Const.Left); Assert(str^ = "abc ", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 4, 0, Const.Right); Assert(str^ = " abc", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 5, 0, Const.Center); Assert(str^ = " abc ", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, "abc", 5, 0, Const.Center + Const.Upper); Assert(str^ = " ABC ", __LINE__);
        Str.Assign(str, ""); Str.FormatString(str, " abc ", 7, 0, Const.Center + Const.Alt); Assert(str^ = "  Abc  ", __LINE__);

        (* Integer formatting *)
        Str.Assign(str, ""); Str.FormatInteger(str, -123, 0, {}); Assert(str^ = "-123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, -123, 5, {}); Assert(str^ = " -123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, -123, 5, Const.Right); Assert(str^ = " -123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, -123, 5, Const.Left); Assert(str^ = "-123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, -123, 6, Const.Center); Assert(str^ = " -123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 0, {}); Assert(str^ = "123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 4, {}); Assert(str^ = " 123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 4, Const.Right); Assert(str^ = " 123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 4, Const.Left); Assert(str^ = "123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 5, Const.Center); Assert(str^ = " 123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 0, Const.Sign); Assert(str^ = "+123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 0, Const.Spc); Assert(str^ = " 123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 0, Const.Zero); Assert(str^ = "123", __LINE__);
        Str.Assign(str, ""); Str.FormatInteger(str, 123, 4, Const.Zero); Assert(str^ = "0123", __LINE__);

        (* Real formatting *)
        Str.Assign(str, ""); Str.FormatReal(str, 12.5, 2, 0, Const.Fix); Assert(str^ = "12.50", __LINE__);
        Str.Assign(str, ""); Str.FormatReal(str, 12.5, 2, 8, Const.Fix + Const.Right); Assert(str^ = "   12.50", __LINE__);
        Str.Assign(str, ""); Str.FormatReal(str, 12.5, 2, 8, Const.Fix + Const.Left); Assert(str^ = "12.50   ", __LINE__);
        Str.Assign(str, ""); Str.FormatReal(str, 12.5, 1, 0, Const.Fix + Const.Sign); Assert(str^ = "+12.5", __LINE__);
        Str.Assign(str, ""); Str.FormatReal(str, 12.5, 1, 0, Const.Fix + Const.Spc); Assert(str^ = " 12.5", __LINE__);
        Str.Assign(str, ""); Str.FormatReal(str, 100.0, 3, 0, Const.Exp); Assert(str^ = "1.00E+02", __LINE__);

        (* Cardinal formatting *)
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 0, {}); Assert(str^ = "123", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 5, {}); Assert(str^ = "  123", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 4, Const.Right); Assert(str^ = " 123", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 4, Const.Left); Assert(str^ = "123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 5, Const.Center); Assert(str^ = " 123 ", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 123, 10, 5, Const.Zero); Assert(str^ = "00123", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 5, 2, 0, {}); Assert(str^ = "101", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 5, 2, 5, {}); Assert(str^ = "  101", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 5, 2, 6, Const.Alt + Const.Zero); Assert(str^ = "0b0101", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 9, 8, 0, {}); Assert(str^ = "11", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 9, 8, 0, Const.Alt); Assert(str^ = "0o11", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 15, 16, 0, {}); Assert(str^ = "f", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 15, 16, 0, Const.Upper); Assert(str^ = "F", __LINE__);
        Str.Assign(str, ""); Str.FormatCardinal(str, 15, 16, 0, Const.Alt + Const.Upper); Assert(str^ = "0XF", __LINE__);

        (* DateTime formatting *)
        d := DateTime.EncodeDate(2011, 11, 18);
        Str.Assign(str, ""); Str.FormatDateTime(str, d, 'Date : %y-%m-%d'); Assert(str^ = 'Date : 2011-11-18', __LINE__);
        Str.Assign(str, ""); Str.FormatDateTime(str, d, '%a %d, %b, %y'); Assert(str^ = 'Fri 18, Nov, 2011', __LINE__);
        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        Str.Assign(str, ""); Str.FormatDateTime(str, d, '%y-%m-%dT%H:%M:%S'); Assert(str^ = '2019-11-15T16:43:20', __LINE__);

        Str.Dispose(str);
    END TestFormatting;

BEGIN
    Testing.Begin(test, M);

    TestReserveAssignNewSDupDispose();
    TestAppendAndLn();
    TestExtractInsertReplace();
    TestCompareEqualHash();
    TestFormatting();

    Testing.End(test);
END Run;

END TestString.
