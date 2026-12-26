MODULE TestArrayOfChar;
IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, Const, Type, Char, Str := ArrayOfChar;

TYPE
    TEST = Testing.TEST;
    BufWriter = RECORD(Type.Stream)
        buf : ARRAY 64 OF CHAR;
        pos : LENGTH;
    END;

CONST
    M = "TestArrayOfChar";

PROCEDURE (VAR w : BufWriter) WriteChar*(ch : CHAR);
BEGIN
    IF w.pos < LEN(w.buf) - 1 THEN
        w.buf[w.pos] := ch;
        INC(w.pos);
        w.buf[w.pos] := Char.NUL;
    END;
END WriteChar;

PROCEDURE FormatToBuf(str- : ARRAY OF CHAR; width, prec : INTEGER; flags : SET; VAR out : ARRAY OF CHAR);
VAR w : BufWriter;
BEGIN
    w.pos := 0;
    w.buf[0] := Char.NUL;
    Str.Format(w, str, width, prec, flags);
    Str.Assign(out, w.buf);
END FormatToBuf;

PROCEDURE FillString(VAR s : ARRAY OF CHAR);
VAR i : LENGTH;
BEGIN
    i := 0;
    WHILE i <= LEN(s) - 1 DO
        s[i] := CHR(i MOD 255 + 1);
        INC(i);
    END;
END FillString;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestLengthClearNulFillAssign;
    VAR
        str : ARRAY 257 OF CHAR;
        dst : ARRAY 10 OF CHAR;
        chr : ARRAY 1 OF CHAR;
        i : LENGTH;
        res : BOOLEAN;
    BEGIN
        chr[0] := Char.NUL;
        FillString(str);

        (* Capacity *)
        Assert(Str.Capacity(str) = 257, __LINE__);
        Assert(Str.Capacity(chr) = 1, __LINE__);

        (* NulTerminate *)
        Assert(Str.Length(str) = 257, __LINE__);
        Str.NulTerminate(str);
        Assert((str[256] = Char.NUL) & (Str.Length(str) = 256), __LINE__);

        (* Length across 8-byte word boundaries (0..20) and high-bit chars *)
        FOR i := 0 TO 20 DO
            FillString(str);
            str[i] := Char.NUL;
            Assert(Str.Length(str) = i, __LINE__);
        END;
        str[0] := 80X; str[1] := 0FFX; str[2] := 81X; str[3] := 00X;
        Assert(Str.Length(str) = 3, __LINE__);
        Assert(Str.Length("abc") = 3, __LINE__);
        Assert(Str.Length("") = 0, __LINE__);
        Assert(Str.Length(chr) = 0, __LINE__);

        (* Clear *)
        Str.Clear(str);
        Assert(Str.Length(str) = 0, __LINE__);

        (* Assign: short, empty, 1-char, across 8-byte word boundaries, and truncation *)
        Str.Assign(str, "abcde");
        Assert((Str.Length(str) = 5) & Str.Equal(str, "abcde"), __LINE__);
        Str.Assign(str, "");
        Assert((Str.Length(str) = 0) & (str[0] = Char.NUL), __LINE__);
        Str.Assign(chr, "a");
        Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);
        Str.Assign(chr, "ab");
        Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);

        Str.Assign(str, "01234567");
        Assert((Str.Length(str) = 8) & Str.Equal(str, "01234567"), __LINE__);
        Str.Assign(str, "0123456789abcdefXYZ");
        Assert((Str.Length(str) = 19) & Str.Equal(str, "0123456789abcdefXYZ"), __LINE__);
        (* Truncation into 10-byte buffer *)
        Str.Assign(dst, "0123456789abcdef");
        Assert((Str.Length(dst) = 10) & (dst[0] = "0") & (dst[9] = "9"), __LINE__);

        (* FillChar *)
        chr[0] := Char.NUL;
        Str.FillChar(chr, 'a');
        Assert(chr[0] = "a", __LINE__);
        FillString(str);
        Str.FillChar(str, 'a');
        res := TRUE;
        FOR i := 0 TO LEN(str) - 1 DO
            IF str[i] # 'a' THEN res := FALSE END;
        END;
        Assert(res, __LINE__);
    END TestLengthClearNulFillAssign;

    PROCEDURE TestAppendAndExtract;
    VAR
        str : ARRAY 257 OF CHAR;
        dst : ARRAY 10 OF CHAR;
        chr : ARRAY 1 OF CHAR;
    BEGIN
        (* AppendChar *)
        str := "";
        Str.AppendChar(str, Char.NUL);
        Assert((Str.Length(str) = 0) & (str[0] = Char.NUL), __LINE__);
        Str.AppendChar(str, "a");
        Assert((Str.Length(str) = 1) & Str.Equal(str, "a"), __LINE__);
        Str.AppendChar(str, "b");
        Assert((Str.Length(str) = 2) & Str.Equal(str, "ab"), __LINE__);
        (* AppendChar into 1-char buffer: first fits, second ignored *)
        chr[0] := Char.NUL;
        Str.AppendChar(chr, "z");
        Assert((Str.Length(chr) = 1) & (chr[0] = "z"), __LINE__);
        Str.AppendChar(chr, "y");
        Assert((Str.Length(chr) = 1) & (chr[0] = "z"), __LINE__);

        (* Append *)
        str := "";
        Str.Append(str, "abc");
        Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);
        Str.Append(str, "");
        Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);
        Str.Append(str, "123");
        Assert((Str.Length(str) = 6) & Str.Equal(str, "abc123"), __LINE__);
        (* Append truncation at buffer end *)
        Str.Assign(dst, "0123456");
        Str.Append(dst, "ABCDEF");
        Assert((Str.Length(dst) = 10) & (dst[7] = "A") & (dst[9] = "C"), __LINE__);
        FillString(str);
        Str.Append(str, "abc");
        Assert(Str.Length(str) = 257, __LINE__);

        (* Extract *)
        str := "abcde";
        Str.Extract(dst, str, 0, 3);
        Assert((Str.Length(dst) = 3) & Str.Equal(dst, "abc"), __LINE__);
        Str.Extract(dst, str, 2, 3);
        Assert((Str.Length(dst) = 3) & Str.Equal(dst, "cde"), __LINE__);
        Str.Extract(dst, str, 2, 0);
        Assert((Str.Length(dst) = 0) & (dst[0] = Char.NUL), __LINE__);
        Str.Extract(dst, str, 5, 3);
        Assert((Str.Length(dst) = 0) & (dst[0] = Char.NUL), __LINE__);
        str := "0123456789abcdef";
        Str.Extract(dst, str, 0, 20);
        Assert((Str.Length(dst) = 10) & (dst[0] = "0") & (dst[9] = "9"), __LINE__);
        str := "";
        Str.Extract(dst, str, 0, 3);
        Assert(Str.Length(dst) = 0, __LINE__);
        chr[0] := Char.NUL;
        Str.Extract(dst, chr, 0, 1);
        Assert(Str.Length(dst) = 0, __LINE__);
    END TestAppendAndExtract;

    PROCEDURE TestCompareEqualAndSearch;
    VAR
        str : ARRAY 64 OF CHAR;
        chr : ARRAY 1 OF CHAR;
    BEGIN
        (* Compare & Equal: short, empty, 1-char, and across 8-byte word boundaries *)
        str := "abc";
        Assert(Str.Compare(str, "abc") = 0, __LINE__);
        Assert(Str.Equal(str, "abc"), __LINE__);
        Assert(~Str.Equal(str, "abd"), __LINE__);
        Assert(Str.Compare("abc", str) = 0, __LINE__);
        Assert(Str.Compare(str, "def") < 0, __LINE__);
        Assert(Str.Compare("def", str) > 0, __LINE__);
        Assert(Str.Compare(str, "") > 0, __LINE__);
        Assert(Str.Compare("", str) < 0, __LINE__);

        str := "0123456789abcdef";
        Assert(Str.Compare(str, "0123456789abcdef") = 0, __LINE__);
        Assert(Str.Equal(str, "0123456789abcdef"), __LINE__);
        Assert(Str.Compare(str, "0123456789abcdeZ") > 0, __LINE__);
        Assert(Str.Compare(str, "0123456789abcdez") < 0, __LINE__);
        Assert(Str.Compare(str, "01234567") > 0, __LINE__);
        Assert(Str.Compare("01234567", str) < 0, __LINE__);
        Assert(Str.Compare("01234567X", "01234567Y") < 0, __LINE__);
        Assert(Str.Compare("01234567Y", "01234567X") > 0, __LINE__);

        str := "";
        chr[0] := Char.NUL;
        Assert((Str.Compare(str, chr) = 0) & Str.Equal(str, chr), __LINE__);
        str := "a";
        chr[0] := "b";
        Assert((Str.Compare(str, chr) < 0) & ~Str.Equal(str, chr), __LINE__);

        (* IndexChar across word boundaries *)
        chr[0] := 'a';
        Assert(Str.IndexChar('a', chr, 0) = 0, __LINE__);
        Assert(Str.IndexChar('a', chr, 1) = -1, __LINE__);
        Assert(Str.IndexChar('b', chr, 0) = -1, __LINE__);
        Str.Assign(str, "file.dat");
        Assert(Str.IndexChar('.', str, 0) = 4, __LINE__);
        Assert(Str.IndexChar('.', str, 5) = -1, __LINE__);
        Assert(Str.IndexChar('d', str, 0) = 5, __LINE__);
        Assert(Str.IndexChar('d', str, 1) = 5, __LINE__);
        Str.Assign(str, "thisisaverylongfilename.dat");
        Assert(Str.IndexChar('.', str, 3) = 23, __LINE__);
        Assert(Str.IndexChar('.', str, 8) = 23, __LINE__);
        Assert(Str.IndexChar('t', str, 0) = 0, __LINE__);
        Assert(Str.IndexChar('t', str, 1) = 26, __LINE__);
        Assert(Str.IndexChar('Z', str, 0) = -1, __LINE__);

        (* Index: short, 1-char, empty, and multi-char periodic / non-periodic patterns *)
        str := "abc";
        Assert(Str.Index(str, str, 0) = 0, __LINE__);
        Assert(Str.Index("abc", str, 0) = 0, __LINE__);
        Assert(Str.Index("def", str, 0) = -1, __LINE__);
        Assert(Str.Index("abcd", str, 0) = -1, __LINE__);
        Assert(Str.Index("", str, 0) = 0, __LINE__);
        Assert(Str.Index("a", str, 0) = 0, __LINE__);
        Assert(Str.Index("b", str, 0) = 1, __LINE__);
        Assert(Str.Index("c", str, 0) = 2, __LINE__);
        Assert(Str.Index("bc", str, 0) = 1, __LINE__);
        str := "";
        Assert(Str.Index("abc", str, 0) = -1, __LINE__);
        Assert(Str.Index("", str, 0) = 0, __LINE__);
        chr[0] := "a";
        Assert(Str.Index("a", chr, 0) = 0, __LINE__);
        Assert(Str.Index("a", chr, 1) = -1, __LINE__);
        Assert(Str.Index("b", chr, 0) = -1, __LINE__);

        (* Multi-char patterns exercising TwoWay search in OptSpeed & naive search in OptSize *)
        str := "the quick brown fox jumps over the lazy dog";
        Assert(Str.Index("the", str, 0) = 0, __LINE__);
        Assert(Str.Index("quick", str, 0) = 4, __LINE__);
        Assert(Str.Index("jumps over", str, 0) = 20, __LINE__);
        Assert(Str.Index("dog", str, 0) = 40, __LINE__);
        Assert(Str.Index("cat", str, 0) = -1, __LINE__);
        Assert(Str.Index("the", str, 1) = 31, __LINE__);

        str := "ababaabababababac";
        Assert(Str.Index("abababac", str, 0) = 9, __LINE__);
        Assert(Str.Index("abababad", str, 0) = -1, __LINE__);
        str := "aaaaaaaab";
        Assert(Str.Index("aaaab", str, 0) = 4, __LINE__);
        Assert(Str.Index("aaaac", str, 0) = -1, __LINE__);
        str := "gcagagag";
        Assert(Str.Index("gagag", str, 0) = 3, __LINE__);
        (* start > 0 with non-matching pattern must not read past end of str *)
        Assert(Str.Index("hello", "hello world", 6) = -1, __LINE__);
        Assert(Str.Index("world", "hello world", 6) = 6, __LINE__);
        Assert(Str.Index("ab", "abcdef", -1) = -1, __LINE__);
        (* Index must stop at NUL terminator even if trailing bytes exist *)
        str[0] := 'a'; str[1] := 'b'; str[2] := Char.NUL;
        str[3] := 'x'; str[4] := 'y'; str[5] := Char.NUL;
        Assert(Str.Index("xy", str, 0) = -1, __LINE__);
        Assert(Str.Index("xy", str, 3) = -1, __LINE__);
    END TestCompareEqualAndSearch;

    PROCEDURE TestDeleteInsertReplace;
    VAR
        str : ARRAY 32 OF CHAR;
        small : ARRAY 5 OF CHAR;
        chr : ARRAY 1 OF CHAR;
    BEGIN
        (* Delete *)
        str := "abc";
        Str.Delete(str, 0, 3); Assert(Str.Length(str) = 0, __LINE__);
        str := "abc";
        Str.Delete(str, 0, 1); Assert((Str.Length(str) = 2) & Str.Equal(str, "bc"), __LINE__);
        str := "abc";
        Str.Delete(str, 1, 5); Assert((Str.Length(str) = 1) & Str.Equal(str, "a"), __LINE__);
        str := "abc";
        Str.Delete(str, 3, 1); Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);
        str := "abcde";
        Str.Delete(str, 1, 2); Assert((Str.Length(str) = 3) & Str.Equal(str, "ade"), __LINE__);
        Str.Delete(str, 1, 0); Assert((Str.Length(str) = 3) & Str.Equal(str, "ade"), __LINE__);
        chr[0] := "a";
        Str.Delete(chr, 0, 1); Assert(Str.Length(chr) = 0, __LINE__);

        (* InsertChar: empty, full, start < 0, middle, end, pos > n *)
        chr[0] := Char.NUL;
        Str.InsertChar(chr, 'a', 0); Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);
        Str.InsertChar(chr, 'b', 0); Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);

        str := "abc";
        Str.InsertChar(str, " ", 0); Assert((Str.Length(str) = 4) & Str.Equal(str, " abc"), __LINE__);
        str := "abc";
        Str.InsertChar(str, "X", -3); Assert((Str.Length(str) = 4) & Str.Equal(str, "Xabc"), __LINE__);
        str := "abc";
        Str.InsertChar(str, "X", 1); Assert((Str.Length(str) = 4) & Str.Equal(str, "aXbc"), __LINE__);
        str := "abc";
        Str.InsertChar(str, " ", 3); Assert((Str.Length(str) = 4) & Str.Equal(str, "abc "), __LINE__);
        str := "abc";
        Str.InsertChar(str, "Z", 10); Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);

        (* Insert: empty, full, start < 0, middle, end, start > n, overflow *)
        chr[0] := Char.NUL;
        Str.Insert(chr, 'a', 0); Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);
        Str.Insert(chr, 'b', 0); Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);

        str := "";
        Str.Insert(str, "abc", 0); Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);
        Str.Insert(str, "", 0);    Assert((Str.Length(str) = 3) & Str.Equal(str, "abc"), __LINE__);
        Str.Insert(str, " ", 0);   Assert((Str.Length(str) = 4) & Str.Equal(str, " abc"), __LINE__);
        Str.Insert(str, "XY", 2);  Assert((Str.Length(str) = 6) & Str.Equal(str, " aXYbc"), __LINE__);
        Str.Insert(str, "!", -2);  Assert((Str.Length(str) = 7) & Str.Equal(str, "! aXYbc"), __LINE__);
        Str.Insert(str, "Z", 7);   Assert((Str.Length(str) = 8) & Str.Equal(str, "! aXYbcZ"), __LINE__);
        Str.Insert(str, "NO", 20); Assert((Str.Length(str) = 8) & Str.Equal(str, "! aXYbcZ"), __LINE__);

        Str.Assign(small, "ab");
        Str.Insert(small, "123", 1); Assert((Str.Length(small) = 5) & Str.Equal(small, "a123b"), __LINE__);
        Str.Insert(small, "X", 0);   Assert((Str.Length(small) = 5) & Str.Equal(small, "a123b"), __LINE__);

        (* Replace *)
        str := "abc";
        Str.Replace(str, "b", "d", 0); Assert(Str.Equal(str, "adc"), __LINE__);
        str := "abcd";
        Str.Replace(str, "cd", "ef", 0); Assert(Str.Equal(str, "abef"), __LINE__);
        str := "abcde";
        Str.Replace(str, "bcd", "X", 0); Assert(Str.Equal(str, "aXe"), __LINE__);
        str := "abcde";
        Str.Replace(str, "bcd", "", 0); Assert(Str.Equal(str, "ae"), __LINE__);
        str := "abc";
        Str.Replace(str, "b", "12345", 0); Assert(Str.Equal(str, "a12345c"), __LINE__);
        str := "a-a-a";
        Str.Replace(str, "a", "Z", 1); Assert(Str.Equal(str, "a-Z-a"), __LINE__);
        str := "abc";
        Str.Replace(str, "def", "abc", 0); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc";
        Str.Replace(str, "abc", "def", 3); Assert(Str.Equal(str, "abc"), __LINE__);

        chr[0] := "a";
        Str.Replace(chr, "a", "b", 0); Assert((Str.Length(chr) = 1) & (chr[0] = "b"), __LINE__);
        chr[0] := "a";
        Str.Replace(chr, "b", "a", 0); Assert((Str.Length(chr) = 1) & (chr[0] = "a"), __LINE__);
        chr[0] := Char.NUL;
        Str.Replace(chr, "a", "b", 0); Assert(Str.Length(chr) = 0, __LINE__);
    END TestDeleteInsertReplace;

    PROCEDURE TestTrimPadCase;
    VAR
        str : ARRAY 32 OF CHAR;
        chr : ARRAY 1 OF CHAR;
    BEGIN
        (* LeftTrim *)
        str := "abc";     Str.LeftTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := " abc";    Str.LeftTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "    abc"; Str.LeftTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "    ";    Str.LeftTrim(str); Assert(str[0] = Char.NUL, __LINE__);
        (* Control chars: TAB, LF, CR *)
        str[0] := Char.TAB; str[1] := Char.LF; str[2] := 'x'; str[3] := Char.NUL;
        Str.LeftTrim(str); Assert(Str.Equal(str, "x"), __LINE__);
        chr[0] := Char.NUL; Str.LeftTrim(chr); Assert(chr[0] = Char.NUL, __LINE__);
        chr[0] := "a";      Str.LeftTrim(chr); Assert(chr[0] = "a", __LINE__);
        chr[0] := " ";      Str.LeftTrim(chr); Assert(chr[0] = Char.NUL, __LINE__);

        (* RightTrim *)
        str := "abc";    Str.RightTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc ";   Str.RightTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc   "; Str.RightTrim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "    ";   Str.RightTrim(str); Assert(str[0] = Char.NUL, __LINE__);
        str[0] := 'x'; str[1] := Char.CR; str[2] := Char.LF; str[3] := Char.NUL;
        Str.RightTrim(str); Assert(Str.Equal(str, "x"), __LINE__);
        chr[0] := Char.NUL; Str.RightTrim(chr); Assert(chr[0] = Char.NUL, __LINE__);
        chr[0] := "a";      Str.RightTrim(chr); Assert(chr[0] = "a", __LINE__);
        chr[0] := " ";      Str.RightTrim(chr); Assert(chr[0] = Char.NUL, __LINE__);

        (* Trim *)
        str := "abc";     Str.Trim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc ";    Str.Trim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := " abc   "; Str.Trim(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "    ";    Str.Trim(str); Assert(str[0] = Char.NUL, __LINE__);
        chr[0] := Char.NUL; Str.Trim(chr); Assert(chr[0] = Char.NUL, __LINE__);
        chr[0] := "a";      Str.Trim(chr); Assert(chr[0] = "a", __LINE__);
        chr[0] := " ";      Str.Trim(chr); Assert(chr[0] = Char.NUL, __LINE__);

        (* LeftPad & RightPad *)
        chr[0] := Char.NUL; Str.LeftPad(chr, 0, ' '); Assert(chr[0] = Char.NUL, __LINE__);
        Str.LeftPad(chr, 1, ' '); Assert(chr[0] = ' ', __LINE__);
        chr[0] := Char.NUL; Str.LeftPad(chr, 2, ' '); Assert(chr[0] = ' ', __LINE__);
        str := "abc"; Str.LeftPad(str, 0, ' '); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc"; Str.LeftPad(str, 3, '0'); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc"; Str.LeftPad(str, 5, ' '); Assert(Str.Equal(str, "  abc"), __LINE__);
        str := "42";  Str.LeftPad(str, 5, '0'); Assert(Str.Equal(str, "00042"), __LINE__);

        chr[0] := Char.NUL; Str.RightPad(chr, 0, ' '); Assert(chr[0] = Char.NUL, __LINE__);
        Str.RightPad(chr, 1, ' '); Assert(chr[0] = ' ', __LINE__);
        chr[0] := Char.NUL; Str.RightPad(chr, 2, ' '); Assert(chr[0] = ' ', __LINE__);
        str := "abc"; Str.RightPad(str, 0, ' '); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc"; Str.RightPad(str, 3, '*'); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "abc"; Str.RightPad(str, 5, ' '); Assert(Str.Equal(str, "abc  "), __LINE__);
        str := "hi";  Str.RightPad(str, 5, '*'); Assert(Str.Equal(str, "hi***"), __LINE__);

        (* LowerCase *)
        str := "abc";   Str.LowerCase(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "ABC";   Str.LowerCase(str); Assert(Str.Equal(str, "abc"), __LINE__);
        str := "AbC1!"; Str.LowerCase(str); Assert(Str.Equal(str, "abc1!"), __LINE__);
        str := "";      Str.LowerCase(str); Assert(str[0] = Char.NUL, __LINE__);
        chr[0] := Char.NUL; Str.LowerCase(chr); Assert(chr[0] = Char.NUL, __LINE__);
        chr[0] := "a";      Str.LowerCase(chr); Assert(chr[0] = "a", __LINE__);
        chr[0] := "A";      Str.LowerCase(chr); Assert(chr[0] = "a", __LINE__);

        (* UpperCase *)
        str := "abc";   Str.UpperCase(str); Assert(Str.Equal(str, "ABC"), __LINE__);
        str := "ABC";   Str.UpperCase(str); Assert(Str.Equal(str, "ABC"), __LINE__);
        str := "AbC1!"; Str.UpperCase(str); Assert(Str.Equal(str, "ABC1!"), __LINE__);
        str := "";      Str.UpperCase(str); Assert(str[0] = Char.NUL, __LINE__);
        chr[0] := Char.NUL; Str.UpperCase(chr); Assert(chr[0] = Char.NUL, __LINE__);
        chr[0] := "a";      Str.UpperCase(chr); Assert(chr[0] = "A", __LINE__);
        chr[0] := "A";      Str.UpperCase(chr); Assert(chr[0] = "A", __LINE__);

        (* Capitalize *)
        str := "abc";   Str.Capitalize(str); Assert(Str.Equal(str, "Abc"), __LINE__);
        str := " abc";  Str.Capitalize(str); Assert(Str.Equal(str, " Abc"), __LINE__);
        str := "   ";   Str.Capitalize(str); Assert(Str.Equal(str, "   "), __LINE__);
        str := "";      Str.Capitalize(str); Assert(str[0] = Char.NUL, __LINE__);
        str := "a";     Str.Capitalize(str); Assert(Str.Equal(str, "A"), __LINE__);
        (* Non-NUL-terminated 1-char control buffer must not read out of bounds *)
        chr[0] := " ";  Str.Capitalize(chr); Assert(chr[0] = " ", __LINE__);
        chr[0] := "a";  Str.Capitalize(chr); Assert(chr[0] = "A", __LINE__);
    END TestTrimPadCase;

    PROCEDURE TestPrefixSuffixMatchFormatHash;
    VAR
        str : ARRAY 64 OF CHAR;
        buf : ARRAY 64 OF CHAR;
    BEGIN
        (* StartsWith *)
        str := "abc";
        Assert(Str.StartsWith(str, 'a'), __LINE__);
        Assert(Str.StartsWith(str, 'ab'), __LINE__);
        Assert(Str.StartsWith(str, 'abc'), __LINE__);
        Assert(Str.StartsWith(str, ""), __LINE__);
        Assert(~Str.StartsWith(str, 'b'), __LINE__);
        Assert(~Str.StartsWith(str, 'abcd'), __LINE__);
        Assert(Str.StartsWith("hello world", "hello"), __LINE__);
        Assert(~Str.StartsWith("hello world", "world"), __LINE__);

        (* EndsWith *)
        str := "abc";
        Assert(Str.EndsWith(str, 'c'), __LINE__);
        Assert(Str.EndsWith(str, 'bc'), __LINE__);
        Assert(Str.EndsWith(str, 'abc'), __LINE__);
        Assert(Str.EndsWith(str, ""), __LINE__);
        Assert(~Str.EndsWith(str, 'a'), __LINE__);
        Assert(~Str.EndsWith(str, '0abc'), __LINE__);
        Assert(Str.EndsWith("hello world", "world"), __LINE__);
        Assert(~Str.EndsWith("hello world", "hello"), __LINE__);

        (* Match: exact, empty, *, ?, multiple *, case-sensitive & case-insensitive *)
        Assert(Str.Match("", "", FALSE), __LINE__);
        Assert(~Str.Match("a", "", FALSE), __LINE__);
        Assert(Str.Match("", "*", FALSE), __LINE__);
        Assert(~Str.Match("", "?", FALSE), __LINE__);
        Assert(Str.Match("a", "?", FALSE), __LINE__);
        Assert(~Str.Match("ab", "?", FALSE), __LINE__);
        Assert(Str.Match("abc", "a?c", FALSE), __LINE__);
        Assert(Str.Match("aBc", "a?c", FALSE), __LINE__);
        Assert(~Str.Match("ac", "a?c", FALSE), __LINE__);
        Assert(Str.Match("Filename.exe", "*.exe", FALSE), __LINE__);
        Assert(~Str.Match("Filename.exe", "f*.exe", FALSE), __LINE__);
        Assert(Str.Match("Filename.exe", "f*.exe", TRUE), __LINE__);
        Assert(~Str.Match("Filename.exe", "x*.exe", TRUE), __LINE__);
        Assert(Str.Match("abc123def456ghi", "*123*456*", FALSE), __LINE__);
        Assert(Str.Match("abcdef", "a**f", FALSE), __LINE__);
        Assert(~Str.Match("abc", "abcd", FALSE), __LINE__);

        (* Format *)
        FormatToBuf("abc", 0, 0, {}, buf); Assert(Str.Equal(buf, "abc"), __LINE__);
        FormatToBuf("abc", 0, 2, {}, buf); Assert(Str.Equal(buf, "ab"), __LINE__);
        FormatToBuf("abc", 5, 0, Const.Left, buf); Assert(Str.Equal(buf, "abc  "), __LINE__);
        FormatToBuf("abc", 5, 0, Const.Right, buf); Assert(Str.Equal(buf, "  abc"), __LINE__);
        FormatToBuf("abc", 5, 0, Const.Center, buf); Assert(Str.Equal(buf, " abc "), __LINE__);
        FormatToBuf("abc", 6, 0, Const.Center, buf); Assert(Str.Equal(buf, " abc  "), __LINE__);
        FormatToBuf("abc", 2, 0, Const.Right, buf); Assert(Str.Equal(buf, "abc"), __LINE__);
        FormatToBuf("abc", 5, 0, Const.Center + Const.Upper, buf); Assert(Str.Equal(buf, " ABC "), __LINE__);
        FormatToBuf(" abc", 6, 0, Const.Right + Const.Alt, buf); Assert(Str.Equal(buf, "   Abc"), __LINE__);
        FormatToBuf("   ", 3, 0, Const.Alt, buf); Assert(Str.Equal(buf, "   "), __LINE__);

        (* Hash: FNV-1a vectors across 0, 1, 6, 8, 9, and 17 bytes (word-loop & tail-loop parity) *)
        str := "";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0CBF29CE484222325H, 0811C9DC5H)), __LINE__);
        str := "a";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0AF63DC4C8601EC8CH, 0E40C292CH)), __LINE__);
        str := "foobar";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 085944171F73967E8H, 0BF9CF968H)), __LINE__);
        str := "01234567";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0593C2A4DD0080BFDH, 0D97F649DH)), __LINE__);
        str := "012345678";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0A947A7387DABFFBFH, 0088B6FBFH)), __LINE__);
        str := "0123456789abcdefX";
        Assert(Str.Hash(str) = LENGTH(SEL(SIZE(SYSTEM.ADDRESS) = 8, 0353D21CF45A643DFH, 01244E7FFH)), __LINE__);
    END TestPrefixSuffixMatchFormatHash;

BEGIN
    Testing.Begin(test, M);

    TestLengthClearNulFillAssign();
    TestAppendAndExtract();
    TestCompareEqualAndSearch();
    TestDeleteInsertReplace();
    TestTrimPadCase();
    TestPrefixSuffixMatchFormatHash();

    Testing.End(test);
END Run;

END TestArrayOfChar.
