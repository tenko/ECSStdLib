(* Tests are ported from Lua testing suite *)
MODULE TestStringPattern;
IMPORT Testing := O2Testing IN Std;
IN Std IMPORT Char, ArrayOfChar, StringPattern;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestStringPattern";

PROCEDURE Run* (VAR test: TEST);
VAR
    str : ARRAY 64 OF CHAR;
    pat : StringPattern.Pattern;

    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE Equal(check- : ARRAY OF CHAR; index : INTEGER): BOOLEAN;
    VAR start, len, i : LENGTH;
    BEGIN
        IF ~pat.Capture(index, start, len) THEN RETURN FALSE END;
        IF ArrayOfChar.Length(check) # len THEN RETURN FALSE END;
        i := 0;
        WHILE len > 0 DO
            IF check[i] # str[start] THEN RETURN FALSE END;
            INC(start);
            DEC(len);
            INC(i);
        END;
        RETURN TRUE
    END Equal;

    PROCEDURE TestFindAndPlain;
    BEGIN
        str := '';
        Assert(pat.Match("", str), __LINE__);
        Assert(~pat.Match("a", str), __LINE__);
        Assert(pat.Find("", str, 0) = 0, __LINE__);
        Assert(pat.Find("a", str, 0) = -1, __LINE__);

        str := 'alo';
        Assert(pat.Find("", str, 0) = 0, __LINE__);
        Assert(pat.Find("a", str, -1) = -1, __LINE__);
        Assert(pat.Find("a", str, 3) = -1, __LINE__);

        str := 'ao ao ao';
        Assert(pat.Find("c", str, 0) = -1, __LINE__);
        Assert(pat.Find("a", str, 0) = 0, __LINE__);
        Assert(pat.Find("ao", str, 1) = 3, __LINE__);
        Assert(pat.Find("ao", str, 6) = 6, __LINE__);
        Assert(pat.Find("ao", str, 7) = -1, __LINE__);

        str := 'ao ao ab';
        Assert(pat.Find("ab", str, 0) = 6, __LINE__);
        Assert(pat.Find("b", str, 0) = 7, __LINE__);

        str := 'alo123alo';
        Assert(pat.Find("12", str, 0) = 3, __LINE__);
        Assert(Equal("12", 0), __LINE__);
        Assert(pat.Find("^12", str, 0) = -1, __LINE__);
        Assert(pat.Find("^12", str, 3) = 3, __LINE__);
        (* Find with pattern returns START index of match, not end index *)
        Assert(pat.Find("%d+", str, 0) = 3, __LINE__);
        Assert(Equal("123", 0), __LINE__);
        Assert(pat.Match("123", str) & Equal("123", 0), __LINE__);
    END TestFindAndPlain;

    PROCEDURE TestRepetitionsAndAnchors;
    BEGIN
        str := "aaab";
        Assert(pat.Match(".*b", str) & Equal("aaab", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match(".*a", str) & Equal("aaa", 0), __LINE__);

        str := "b";
        Assert(pat.Match(".*b", str) & Equal("b", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match(".+a", str) & Equal("aaa", 0), __LINE__);

        str := "b";
        Assert(~pat.Match(".+b", str), __LINE__);

        str := "aaab";
        Assert(pat.Match(".?b", str) & Equal("ab", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match(".?a", str) & Equal("aa", 0), __LINE__);

        str := "b";
        Assert(pat.Match(".?b", str) & Equal("b", 0), __LINE__);

        (* Optional '?' backtracking when character matches but rest requires skipping it *)
        str := "a";
        Assert(pat.Match("a?a", str) & Equal("a", 0), __LINE__);

        str := "aaab";
        Assert(pat.Match("a*", str) & Equal("aaa", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match("^.*$", str) & Equal("aaa", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match("b*", str) & Equal("", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match("ab*a", str) & Equal("aa", 0), __LINE__);

        str := "aba";
        Assert(pat.Match("ab*a", str) & Equal("aba", 0), __LINE__);

        str := "aaab";
        Assert(pat.Match("a+", str) & Equal("aaa", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match("^.+$", str) & Equal("aaa", 0), __LINE__);

        str := "aaa";
        Assert(~pat.Match("b+", str), __LINE__);
        Assert(~pat.Match("ab+a", str), __LINE__);
        Assert(~pat.Match("bb*", str), __LINE__);

        str := "aba";
        Assert(pat.Match("ab+a", str) & Equal("aba", 0), __LINE__);

        str := "a$a";
        Assert(pat.Match(".$", str) & Equal("a", 0), __LINE__);
        Assert(pat.Match(".%$", str) & Equal("a$", 0), __LINE__);
        Assert(pat.Match(".$.", str) & Equal("a$a", 0), __LINE__);
        Assert(~pat.Match("$$", str), __LINE__);
        Assert(pat.Match("$", str) & Equal("", 0), __LINE__);

        str := "a$b";
        Assert(~pat.Match("a$", str), __LINE__);

        str := "aaab";
        Assert(pat.Match("a-", str) & Equal("", 0), __LINE__);

        str := "aaa";
        Assert(pat.Match("^.-$", str) & Equal("aaa", 0), __LINE__);

        str := "aabaaabaaabaaaba";
        Assert(pat.Match("b.*b", str) & Equal("baaabaaabaaab", 0), __LINE__);
        Assert(pat.Match("b.-b", str) & Equal("baaab", 0), __LINE__);

        str := "alo xo";
        Assert(pat.Match(".o$", str) & Equal("xo", 0), __LINE__);

        (* ^ anchor *)
        str := "xyzabc";
        Assert(~pat.Match("^abc", str), __LINE__);
        Assert(pat.Match("^xyz", str) & Equal("xyz", 0), __LINE__);
    END TestRepetitionsAndAnchors;

    PROCEDURE TestClassesAndEscapes;
    BEGIN
        (* %a / %A - letters *)
        str := "123aLo_ALO";
        Assert(pat.Match("%a+", str) & Equal("aLo", 0), __LINE__);
        Assert(pat.Match("%A+", str) & Equal("123", 0), __LINE__);

        (* %l / %L - lowercase *)
        str := "aloALO";
        Assert(pat.Match("%l*", str) & Equal("alo", 0), __LINE__);
        Assert(pat.Match("%L+", str) & Equal("ALO", 0), __LINE__);

        (* %u / %U - uppercase *)
        str := "aloALO123";
        Assert(pat.Match("%u+", str) & Equal("ALO", 0), __LINE__);
        Assert(pat.Match("%U+", str) & Equal("alo", 0), __LINE__);

        (* %d / %D - digits *)
        str := "abc456def";
        Assert(pat.Match("%d+", str) & Equal("456", 0), __LINE__);
        Assert(pat.Match("%D+", str) & Equal("abc", 0), __LINE__);

        (* %w / %W - alphanumeric *)
        str := "---aB9---";
        Assert(pat.Match("%w+", str) & Equal("aB9", 0), __LINE__);
        Assert(pat.Match("%W+", str) & Equal("---", 0), __LINE__);

        (* %x / %X - hexadecimal *)
        str := "zz09afAFzz";
        Assert(pat.Match("%x+", str) & Equal("09afAF", 0), __LINE__);
        Assert(pat.Match("%X+", str) & Equal("zz", 0), __LINE__);

        (* %s / %S - whitespace *)
        str := "abc  def";
        Assert(pat.Match("%s+", str) & Equal("  ", 0), __LINE__);
        Assert(pat.Match("%S+", str) & Equal("abc", 0), __LINE__);

        (* %p / %P - punctuation *)
        str := "abc.,!def";
        Assert(pat.Match("%p+", str) & Equal(".,!", 0), __LINE__);
        Assert(pat.Match("%P+", str) & Equal("abc", 0), __LINE__);

        (* %g / %G - graphical *)
        str := "  !a9  ";
        Assert(pat.Match("%g+", str) & Equal("!a9", 0), __LINE__);
        Assert(pat.Match("%G+", str) & Equal("  ", 0), __LINE__);

        (* %c / %C - control characters *)
        str[0] := 'a'; str[1] := Char.TAB; str[2] := Char.LF; str[3] := 'b'; str[4] := Char.NUL;
        Assert(pat.Match("%c+", str), __LINE__);
        Assert(pat.Match("%C+", str) & Equal("a", 0), __LINE__);

        (* Escaped magic characters *)
        str := "100% (a+b)*[c]-d?^$.";
        Assert(pat.Match("100%%", str) & Equal("100%", 0), __LINE__);
        Assert(pat.Match("%(a%+b%)%*%[c%]%-d%?%^%$%.", str) & Equal("(a+b)*[c]-d?^$.", 0), __LINE__);
    END TestClassesAndEscapes;

    PROCEDURE TestBracketClasses;
    BEGIN
        (* Simple sets and negated sets *)
        str := "xyzabccba123";
        Assert(pat.Match("[abc]+", str) & Equal("abccba", 0), __LINE__);
        Assert(pat.Match("[^abc]+", str) & Equal("xyz", 0), __LINE__);

        (* Character ranges *)
        str := "###hello1234WORLD###";
        Assert(pat.Match("[a-z]+", str) & Equal("hello", 0), __LINE__);
        Assert(pat.Match("[0-9]+", str) & Equal("1234", 0), __LINE__);
        Assert(pat.Match("[A-Z]+", str) & Equal("WORLD", 0), __LINE__);
        Assert(pat.Match("[a-z0-9A-Z]+", str) & Equal("hello1234WORLD", 0), __LINE__);

        (* Character classes inside brackets *)
        str := "  var_123 = 42";
        Assert(pat.Match("[%a_][%w_]*", str) & Equal("var_123", 0), __LINE__);
        Assert(pat.Match("[^%s=]+", str) & Equal("var_123", 0), __LINE__);

        (* Escaped ']' and '%' and literal '-' inside brackets; ']' is NOT part of [...] *)
        str := "a]b%c-d";
        Assert(pat.Match("[a%]b]+", str) & Equal("a]b", 0), __LINE__);
        Assert(pat.Match("[%%c]+", str) & Equal("%c", 0), __LINE__);
        Assert(pat.Match("[-cd]+", str) & Equal("c-d", 0), __LINE__);
        Assert(pat.Match("[cd-]+", str) & Equal("c-d", 0), __LINE__);
        str := "]";
        Assert(~pat.Match("[abc]", str), __LINE__);
        Assert(pat.Match("[^abc]", str) & Equal("]", 0), __LINE__);

        (* Bracket classes with *, ?, - suffixes *)
        str := "foo,bar,baz";
        Assert(pat.Match("[^,]+", str) & Equal("foo", 0), __LINE__);
        Assert(pat.Match("[a-z]-,", str) & Equal("foo,", 0), __LINE__);
    END TestBracketClasses;

    PROCEDURE TestCapturesBalanceFrontier;
    VAR
        start, len : LENGTH;
    BEGIN
        (* Single capture and negative/out-of-range Capture index *)
        str := "alo xyzK";
        Assert(pat.Match("(%w+)K", str), __LINE__);
        Assert((pat.level = 1) & Equal("xyzK", 0) & Equal("xyz", 1), __LINE__);
        Assert(~pat.Capture(-1, start, len), __LINE__);
        Assert(~pat.Capture(2, start, len), __LINE__);

        str := "254 K";
        Assert(pat.Match("(%d*)K", str) & Equal("", 1), __LINE__);

        str := "alo ";
        Assert(pat.Match("(%w*)$", str) & Equal("", 1), __LINE__);
        Assert(~pat.Match("(%w+)$", str), __LINE__);

        (* Multiple sequential captures *)
        str := "key123 = value456";
        Assert(pat.Match("(%w+)%s*=%s*(%w+)", str), __LINE__);
        Assert(pat.level = 2, __LINE__);
        Assert(Equal("key123 = value456", 0), __LINE__);
        Assert(Equal("key123", 1), __LINE__);
        Assert(Equal("value456", 2), __LINE__);
        Assert(~pat.Capture(3, start, len), __LINE__);

        (* Nested captures *)
        str := "  foo42  ";
        Assert(pat.Match("((%a+)(%d+))", str), __LINE__);
        Assert(pat.level = 3, __LINE__);
        Assert(Equal("foo42", 1), __LINE__);
        Assert(Equal("foo", 2), __LINE__);
        Assert(Equal("42", 3), __LINE__);

        (* Empty position capture () stores current offset and CAP_POSITION (-2) *)
        str := "hello world";
        Assert(pat.Match("()world", str), __LINE__);
        Assert(pat.Capture(1, start, len) & (start = 6) & (len = -2), __LINE__);

        (* Backtracking undoes failed captures cleanly *)
        str := "abc def1";
        Assert(pat.Match("(%a+)%d", str), __LINE__);
        Assert((pat.level = 1) & Equal("def", 1), __LINE__);

        (* Backreferences %1..%9 *)
        str := "hello world world!";
        Assert(pat.Match("(%a+)%s+%1", str), __LINE__);
        Assert(Equal("world world", 0) & Equal("world", 1), __LINE__);

        str := "abab!";
        Assert(pat.Match("(%a+)%1!", str), __LINE__);
        Assert(Equal("abab!", 0) & Equal("ab", 1), __LINE__);

        str := "abc def";
        Assert(~pat.Match("(%a+)%s+%1", str), __LINE__);

        str := "a";
        Assert(pat.Match("(%d*)%1a", str) & Equal("a", 0) & Equal("", 1), __LINE__);

        (* Balanced %bxy *)
        str := "(9 ((8))(\0) 7) \0\0 a b ()(c)() a";
        Assert(pat.Match("%b()", str) & Equal("(9 ((8))(\0) 7)", 0), __LINE__);

        str := "alo 'oi' alo";
        Assert(pat.Match("%b''", str) & Equal("'oi'", 0), __LINE__);

        str := "pre {a {b {c}} d} post";
        Assert(pat.Match("%b{}", str) & Equal("{a {b {c}} d}", 0), __LINE__);

        str := "unbalanced (a b";
        Assert(~pat.Match("%b()", str), __LINE__);
        str := "((a) b";
        Assert(~pat.Match("^%b()", str), __LINE__);

        str := "no brackets here";
        Assert(~pat.Match("%b[]", str), __LINE__);

        (* Frontier %f[set]: mid-string, start-of-string, and negated set *)
        str := " alo aalo allo";
        Assert(pat.Match("%f[%S](.-%f[%s].-%f[%S])", str) & Equal("alo ", 0), __LINE__);

        str := "hello world";
        Assert(pat.Match("%f[%a]%a+", str) & Equal("hello", 0), __LINE__);
        Assert(pat.Match("%f[%a]world%f[^%a]", str) & Equal("world", 0), __LINE__);
        Assert(~pat.Match("%f[%a]hell%f[^%a]", str), __LINE__);
    END TestCapturesBalanceFrontier;

    PROCEDURE TestErrorCodes;
    VAR
        start, len : LENGTH;
        tooMany : ARRAY 128 OF CHAR;
        deep : ARRAY 512 OF CHAR;
        i : INTEGER;
    BEGIN
        str := "a";

        (* ERROR_INVALID_PATTERN_CAPTURE *)
        Assert(~pat.Match("(.", str) & (pat.error = StringPattern.ERROR_INVALID_PATTERN_CAPTURE), __LINE__);
        Assert(~pat.Capture(0, start, len), __LINE__);
        Assert(~pat.Match(".)", str) & (pat.error = StringPattern.ERROR_INVALID_PATTERN_CAPTURE), __LINE__);
        Assert(~pat.Match("((a)", str) & (pat.error = StringPattern.ERROR_INVALID_PATTERN_CAPTURE), __LINE__);

        (* ERROR_MALFORMED_PATTERN *)
        Assert(~pat.Match("[a", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("[]", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("[^]", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("[a%]", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("[a%", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%b", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%ba", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%f", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%fa", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);
        Assert(~pat.Match("%f[a", str) & (pat.error = StringPattern.ERROR_MALFORMED_PATTERN), __LINE__);

        (* ERROR_INVALID_CAPTURE_IDX *)
        Assert(~pat.Match("%0", str) & (pat.error = StringPattern.ERROR_INVALID_CAPTURE_IDX), __LINE__);
        Assert(~pat.Match("%1", str) & (pat.error = StringPattern.ERROR_INVALID_CAPTURE_IDX), __LINE__);
        Assert(~pat.Match("%9", str) & (pat.error = StringPattern.ERROR_INVALID_CAPTURE_IDX), __LINE__);
        Assert(~pat.Match("(a%1)", str) & (pat.error = StringPattern.ERROR_INVALID_CAPTURE_IDX), __LINE__);
        Assert(~pat.Match("()%1", str) & (pat.error = StringPattern.ERROR_INVALID_CAPTURE_IDX), __LINE__);

        (* ERROR_TO_MANY_CAPTURE (> 32 captures) *)
        FOR i := 0 TO 32 DO
            tooMany[2 * i] := '(';
            tooMany[2 * i + 1] := ')';
        END;
        tooMany[66] := Char.NUL;
        Assert(~pat.Match(tooMany, str) & (pat.error = StringPattern.ERROR_TO_MANY_CAPTURE), __LINE__);

        (* ERROR_TO_COMPLEX (recursion depth > MAXCCALLS = 200) *)
        FOR i := 0 TO 204 DO
            deep[2 * i] := 'a';
            deep[2 * i + 1] := '-';
        END;
        deep[410] := Char.NUL;
        str := "a";
        Assert(~pat.Match(deep, str) & (pat.error = StringPattern.ERROR_TO_COMPLEX), __LINE__);
    END TestErrorCodes;

BEGIN
    Testing.Begin(test, M);

    TestFindAndPlain();
    TestRepetitionsAndAnchors();
    TestClassesAndEscapes();
    TestBracketClasses();
    TestCapturesBalanceFrontier();
    TestErrorCodes();

    Testing.End(test);
END Run;

END TestStringPattern.
