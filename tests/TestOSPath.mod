MODULE TestOSPath;
IMPORT Testing := O2Testing IN Std;
IN Std IMPORT S := ArrayOfChar, Str := String, OSDir, Pth := OSPath;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestOSPath";
    SEP = Pth.SEP;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestDirName;
    VAR s, pth : Str.STRING;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL; pth := NIL;

        Pth.DirName(pth, ""); Assert(pth^ = ".", __LINE__);
        Pth.DirName(pth, " "); Assert(pth^ = ".", __LINE__);
        Pth.DirName(pth, "a"); Assert(pth^ = ".", __LINE__);
        Pth.DirName(pth, SEP); Assert(pth^ = SEP, __LINE__);

        Str.Assign(s, "filename"); A(SEP);
        Pth.DirName(pth, s^); Assert(pth^ = ".", __LINE__);

        Str.Assign(s, SEP); A("filename"); A(SEP);
        Pth.DirName(pth, s^); Assert(pth^ = SEP, __LINE__);

        Str.Assign(s, SEP); A("filename");
        Pth.DirName(pth, s^); Assert(pth^ = SEP, __LINE__);

        Str.Assign(s, "dir"); A(SEP); A("filename"); A(SEP);
        Pth.DirName(pth, s^); Assert(pth^ = "dir", __LINE__);

        Str.Assign(s, "dir"); A(SEP); A("filename");
        Pth.DirName(pth, s^); Assert(pth^ = "dir", __LINE__);

        (* Trailing spaces stripped *)
        Str.Assign(s, "dir"); A(SEP); A("filename   ");
        Pth.DirName(pth, s^); Assert(pth^ = "dir", __LINE__);

        (* Nested path *)
        Str.Assign(s, SEP); A("a"); A(SEP); A("b"); A(SEP); A("c.txt");
        Pth.DirName(pth, s^);
        Str.Assign(s, SEP); A("a"); A(SEP); A("b");
        Assert(pth^ = s^, __LINE__);

        Str.Assign(s, SEP); A("dir"); A(SEP); A("filename");
        Pth.DirName(pth, s^);
        Str.Assign(s, SEP); A("dir");
        Assert(pth^ = s^, __LINE__);

        Str.Dispose(s); Str.Dispose(pth);
    END TestDirName;

    PROCEDURE TestFileName;
    VAR s, pth : Str.STRING;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL; pth := NIL;

        Pth.FileName(pth, ""); Assert(pth^ = "", __LINE__);
        Pth.FileName(pth, " "); Assert(pth^ = "", __LINE__);
        Pth.FileName(pth, "a"); Assert(pth^ = "a", __LINE__);
        Pth.FileName(pth, "filename"); Assert(pth^ = "filename", __LINE__);
        Pth.FileName(pth, SEP); Assert(pth^ = "", __LINE__);

        Str.Assign(s, "filename"); A(SEP);
        Pth.FileName(pth, s^); Assert(pth^ = "", __LINE__);

        Str.Assign(s, SEP); A("filename"); A(SEP);
        Pth.FileName(pth, s^); Assert(pth^ = "", __LINE__);

        Str.Assign(s, SEP); A("filename");
        Pth.FileName(pth, s^); Assert(pth^ = "filename", __LINE__);

        Str.Assign(s, "dir"); A(SEP); A("filename"); A(SEP);
        Pth.FileName(pth, s^); Assert(pth^ = "", __LINE__);

        Str.Assign(s, "dir"); A(SEP); A("filename");
        Pth.FileName(pth, s^); Assert(pth^ = "filename", __LINE__);

        (* Trailing spaces stripped *)
        Str.Assign(s, "dir"); A(SEP); A("filename.txt   ");
        Pth.FileName(pth, s^); Assert(pth^ = "filename.txt", __LINE__);

        (* Deep nested path *)
        Str.Assign(s, SEP); A("a"); A(SEP); A("b"); A(SEP); A("c"); A(SEP); A("file.mod");
        Pth.FileName(pth, s^); Assert(pth^ = "file.mod", __LINE__);

        Str.Dispose(s); Str.Dispose(pth);
    END TestFileName;

    PROCEDURE TestJoin;
    VAR
        s, pth : Str.STRING;
        left, right : ARRAY 32 OF CHAR;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL; pth := NIL;

        left := "path"; right := "filename";
        Pth.Join(pth, left, right);
        Str.Assign(s, "path"); A(SEP); A("filename");
        Assert(pth^ = s^, __LINE__);

        left := SEP; S.Append(left, "path"); S.Append(left, SEP);
        right := SEP; S.Append(right, "filename");
        Pth.Join(pth, left, right);
        Str.Assign(s, SEP); A("path"); A(SEP); A("filename");
        Assert(pth^ = s^, __LINE__);

        left := SEP; S.Append(left, "path"); S.Append(left, SEP); S.Append(left, SEP);
        right := SEP; S.Append(right, SEP); S.Append(right, "filename");
        Pth.Join(pth, left, right);
        Str.Assign(s, SEP); A("path"); A(SEP); A("filename");
        Assert(pth^ = s^, __LINE__);

        left := "path"; right := "";
        Pth.Join(pth, left, right);
        Str.Assign(s, "path"); A(SEP);
        Assert(pth^ = s^, __LINE__);

        left := ""; right := "";
        Pth.Join(pth, left, right);
        Assert(pth^ = SEP, __LINE__);

        (* Empty left with non-empty right, root left, SEP-only right *)
        Pth.Join(pth, "", "filename");
        Str.Assign(s, SEP); A("filename");
        Assert(pth^ = s^, __LINE__);

        Pth.Join(pth, SEP, "filename");
        Assert(pth^ = s^, __LINE__);

        Pth.Join(pth, "dir", SEP);
        Str.Assign(s, "dir"); A(SEP);
        Assert(pth^ = s^, __LINE__);

        Str.Dispose(s); Str.Dispose(pth);
    END TestJoin;

    PROCEDURE TestExtension;
    VAR s, pth : Str.STRING;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL; pth := NIL;

        Str.Assign(s, SEP); A("dir"); A(SEP); A("filename.ext");
        Pth.Extension(pth, s^); Assert(pth^ = ".ext", __LINE__);

        (* Multiple dots extracts last extension *)
        Str.Assign(s, "archive.tar.gz");
        Pth.Extension(pth, s^); Assert(pth^ = ".gz", __LINE__);

        (* Trailing spaces stripped *)
        Pth.Extension(pth, "file.mod   "); Assert(pth^ = ".mod", __LINE__);

        Str.Assign(s, SEP); A("dir"); A(SEP); A("filename.");
        Pth.Extension(pth, s^); Assert(pth^ = "", __LINE__);

        Str.Assign(s, SEP); A("dir"); A(SEP); A("filename");
        Pth.Extension(pth, s^); Assert(pth^ = "", __LINE__);

        (* Dot in parent directory name must not be treated as file extension *)
        Str.Assign(s, SEP); A("dir.with.dot"); A(SEP); A("filename");
        Pth.Extension(pth, s^); Assert(pth^ = "", __LINE__);
        Str.Assign(s, SEP); A("dir.with.dot"); A(SEP); A("filename.txt");
        Pth.Extension(pth, s^); Assert(pth^ = ".txt", __LINE__);

        Pth.Extension(pth, "."); Assert(pth^ = "", __LINE__);
        Pth.Extension(pth, ""); Assert(pth^ = "", __LINE__);

        Str.Dispose(s); Str.Dispose(pth);
    END TestExtension;

    PROCEDURE TestAbsolute;
    VAR s, pth, cwd, exp : Str.STRING;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL; pth := NIL; cwd := NIL; exp := NIL;

        (* Already-absolute path returned unchanged *)
        Str.Assign(s, SEP); A("usr"); A(SEP); A("bin");
        Pth.Absolute(pth, s^);
        Assert(pth^ = s^, __LINE__);

        Pth.Absolute(pth, SEP);
        Assert(pth^ = SEP, __LINE__);

        (* Relative and empty paths resolve against OSDir.Current *)
        OSDir.Current(cwd);
        IF cwd # NIL THEN
            Pth.Absolute(pth, "file.txt");
            Pth.Join(exp, cwd^, "file.txt");
            Assert(pth^ = exp^, __LINE__);

            Str.Assign(s, "sub"); A(SEP); A("file.txt");
            Pth.Absolute(pth, s^);
            Pth.Join(exp, cwd^, s^);
            Assert(pth^ = exp^, __LINE__);

            Pth.Absolute(pth, "");
            Pth.Join(exp, cwd^, "");
            Assert(pth^ = exp^, __LINE__);
        END;

        Str.Dispose(s); Str.Dispose(pth); Str.Dispose(cwd); Str.Dispose(exp);
    END TestAbsolute;

    PROCEDURE TestMatch;
    VAR
        s : Str.STRING;
        pat : ARRAY 32 OF CHAR;
        PROCEDURE A(str- : ARRAY OF CHAR);
        BEGIN Str.Append(s, str) END A;
    BEGIN
        s := NIL;

        (* Exact match, empty match, mismatch *)
        Assert(Pth.Match("", ""), __LINE__);
        Assert(~Pth.Match("a", ""), __LINE__);
        Assert(~Pth.Match("", "a"), __LINE__);
        Assert(Pth.Match("name.c", "name.c"), __LINE__);
        Assert(~Pth.Match("name.c", "name.d"), __LINE__);
        Assert(~Pth.Match("name.c", "name.c.bak"), __LINE__);
        Assert(~Pth.Match("name.c.bak", "name.c"), __LINE__);

        (* '?' matches single non-SEP character, fails on NUL and SEP *)
        Assert(Pth.Match("name.c", "name.?"), __LINE__);
        Assert(~Pth.Match("name.", "name.?"), __LINE__);
        Str.Assign(s, "a"); A(SEP); A("b");
        Assert(~Pth.Match(s^, "a?b"), __LINE__);

        (* '*' wildcards: zero-length match, multiple '*', and tail '*' not crossing SEP *)
        Assert(Pth.Match("", "*"), __LINE__);
        Assert(Pth.Match("abc", "a*"), __LINE__);
        Assert(Pth.Match("ab", "a*b"), __LINE__);
        Assert(Pth.Match("b", "*b"), __LINE__);
        Assert(Pth.Match("axbyc", "a*b*c"), __LINE__);
        Assert(Pth.Match("abc", "a**c"), __LINE__);
        Assert(Pth.Match("anything.txt", "*.txt"), __LINE__);
        Assert(Pth.Match("prefix_middle_suffix", "prefix*suffix"), __LINE__);
        Assert(~Pth.Match("prefix_middle_other", "prefix*suffix"), __LINE__);

        Str.Assign(s, "dir"); A(SEP); A("name.c");
        Assert(~Pth.Match(s^, "*"), __LINE__);
        Assert(~Pth.Match(s^, "dir*"), __LINE__);
        Assert(~Pth.Match(s^, "*.[ch]"), __LINE__);
        pat := "dir"; S.Append(pat, SEP); S.Append(pat, "*");
        Assert(Pth.Match(s^, pat), __LINE__);
        pat := "*"; S.Append(pat, SEP); S.Append(pat, "*.[ch]");
        Assert(Pth.Match(s^, pat), __LINE__);
        Str.Assign(s, "dir"); A(SEP); A("name.h");
        Assert(Pth.Match(s^, pat), __LINE__);
        Str.Assign(s, "dir"); A(SEP); A("name.d");
        Assert(~Pth.Match(s^, pat), __LINE__);

        (* Bracket ranges and negated multi-item classes (excluding NUL and SEP) *)
        Assert(Pth.Match("file5.txt", "file[0-9].txt"), __LINE__);
        Assert(~Pth.Match("filea.txt", "file[0-9].txt"), __LINE__);
        Assert(Pth.Match("fileB.txt", "file[A-Z].txt"), __LINE__);
        Assert(~Pth.Match("name.c", "*.[!a-z]"), __LINE__);
        Assert(Pth.Match("name.1", "*.[!a-z]"), __LINE__);
        Assert(~Pth.Match("name.a", "*.[!a]"), __LINE__);
        Assert(Pth.Match("name.b", "*.[!a]"), __LINE__);
        Assert(~Pth.Match("name.a", "*.[!ab]"), __LINE__);
        Assert(~Pth.Match("name.b", "*.[!ab]"), __LINE__);
        Assert(Pth.Match("name.c", "*.[!ab]"), __LINE__);
        Assert(~Pth.Match("a", "a[!a-z]"), __LINE__);
        Str.Assign(s, "a"); A(SEP); A("b");
        Assert(~Pth.Match(s^, "a[!x]b"), __LINE__);

        (* Empty and unclosed brackets fall back to literal '[' match *)
        Assert(Pth.Match("a[]b", "a[]b"), __LINE__);
        Assert(Pth.Match("a[b", "a[b"), __LINE__);

        Str.Dispose(s);
    END TestMatch;

BEGIN
    Testing.Begin(test, M);

    TestDirName();
    TestFileName();
    TestJoin();
    TestExtension();
    TestAbsolute();
    TestMatch();

    Testing.End(test);
END Run;

END TestOSPath.
