MODULE TestDataConfig;
IN Std IMPORT Testing := O2Testing, DataConfig, ADTStream, String, Type;

TYPE
    TEST = Testing.TEST;

CONST
    ER1 = "Comment without proper start";
    ER2 = "[Section";
    ER3 = "[Section]
          [Section]";
    ER4 = "[]";
    OK1 = "# This is a valid comments";
    OK2 = "[Section]";
    OK3 = "[Section]
           key without value";
    OK4 = "[Section]
           key without value=";
    OK5 = "[Section]
           key=value";
    M = "TestDataConfig";

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE WriteToStream(VAR fh : ADTStream.MemoryStream; str- : ARRAY OF CHAR);
    BEGIN
        IGNORE(fh.Truncate(0));
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        fh.WriteString(str);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
    END WriteToStream;

    PROCEDURE TestSetGetDeleteSections;
    VAR
        parser, badParser : DataConfig.Parser;
        sections : DataConfig.VectorOfSections;
        value, s : String.STRING;
        res : BOOLEAN;
    BEGIN
        value := NIL;
        DataConfig.InitParser(parser);

        (* Empty parser checks *)
        Assert(~parser.HasSection(""), __LINE__);
        Assert(~parser.HasSection("a=b"), __LINE__);
        Assert(~parser.HasSection("missing"), __LINE__);
        Assert(~parser.Get(value, "missing", "k"), __LINE__);
        Assert(~parser.Delete("missing", "k"), __LINE__);
        sections := parser.Sections();
        Assert(sections.Size() = 0, __LINE__);
        sections.Dispose();

        (* Invalid inputs on Get and Delete *)
        Assert(~parser.Get(value, "", "k"), __LINE__);
        Assert(~parser.Get(value, "a=b", "k"), __LINE__);
        Assert(~parser.Get(value, "sec", ""), __LINE__);
        Assert(~parser.Get(value, "sec", "a=b"), __LINE__);
        Assert(~parser.Delete("", "k"), __LINE__);
        Assert(~parser.Delete("a=b", "k"), __LINE__);
        Assert(~parser.Delete("sec", ""), __LINE__);
        Assert(~parser.Delete("sec", "a=b"), __LINE__);

        (* Invalid inputs on Set must not pollute sections *)
        DataConfig.InitParser(badParser);
        Assert(~badParser.Set("", "k", "v"), __LINE__);
        Assert(~badParser.Set("a=b", "k", "v"), __LINE__);
        Assert(~badParser.Set("sec", "", "v"), __LINE__);
        Assert(~badParser.Set("sec", "a=b", "v"), __LINE__);
        Assert(~badParser.HasSection("sec"), __LINE__);
        sections := badParser.Sections();
        Assert(sections.Size() = 0, __LINE__);
        sections.Dispose();
        badParser.Dispose();

        (* Set, Get, case-insensitivity, overwrite, value duplication *)
        Assert(parser.Set("Beta", "Key1", "Val1"), __LINE__);
        Assert(parser.Set("Beta", "Key2", ""), __LINE__);
        Assert(parser.Set("Alpha", "URL", "http://a?x=1&y=2"), __LINE__);
        Assert(parser.Set("Sec", "k", "from-sec"), __LINE__);
        Assert(parser.Set("Sec2", "k", "from-sec2"), __LINE__);

        Assert(parser.HasSection("Beta"), __LINE__);
        Assert(parser.HasSection("BETA"), __LINE__);
        Assert(parser.HasSection("beta"), __LINE__);
        Assert(parser.HasSection("alpha"), __LINE__);
        Assert(~parser.HasSection("gamma"), __LINE__);

        res := parser.Get(value, "BETA", "KEY1");
        Assert(res & (value^ = "Val1"), __LINE__);
        (* Mutating returned string must not affect stored value *)
        String.Assign(value, "mutated");
        res := parser.Get(value, "beta", "key1");
        Assert(res & (value^ = "Val1"), __LINE__);

        (* Missing Get must leave caller's value intact (no NIL clobber / leak) *)
        String.Assign(value, "keep");
        Assert(~parser.Get(value, "beta", "no-such-key"), __LINE__);
        Assert((value # NIL) & (value^ = "keep"), __LINE__);

        (* Overwrite existing key with different casing *)
        Assert(parser.Set("BETA", "KEY1", "Updated"), __LINE__);
        res := parser.Get(value, "beta", "key1");
        Assert(res & (value^ = "Updated"), __LINE__);

        res := parser.Get(value, "beta", "key2");
        Assert(res & (value^ = ""), __LINE__);

        res := parser.Get(value, "ALPHA", "url");
        Assert(res & (value^ = "http://a?x=1&y=2"), __LINE__);

        (* Sections returns all lowercased section names *)
        sections := parser.Sections();
        Assert(sections.Size() = 4, __LINE__);
        sections.Sort(String.Compare);
        s := sections.At(0); Assert(s^ = "alpha", __LINE__);
        s := sections.At(1); Assert(s^ = "beta", __LINE__);
        s := sections.At(2); Assert(s^ = "sec", __LINE__);
        s := sections.At(3); Assert(s^ = "sec2", __LINE__);
        sections.Dispose();

        (* Delete existing and missing keys *)
        Assert(parser.Delete("BETA", "KEY1"), __LINE__);
        Assert(~parser.Delete("BETA", "KEY1"), __LINE__);
        Assert(~parser.Get(value, "beta", "key1"), __LINE__);
        res := parser.Get(value, "beta", "key2");
        Assert(res & (value^ = ""), __LINE__);
        Assert(~parser.Delete("beta", "nonexistent"), __LINE__);

        (* Clear empties sections and entries and allows reuse *)
        parser.Clear();
        Assert(~parser.HasSection("beta"), __LINE__);
        Assert(~parser.Get(value, "alpha", "url"), __LINE__);
        sections := parser.Sections();
        Assert(sections.Size() = 0, __LINE__);
        sections.Dispose();

        Assert(parser.Set("Fresh", "k", "v"), __LINE__);
        res := parser.Get(value, "fresh", "k");
        Assert(res & (value^ = "v"), __LINE__);

        String.Dispose(value);
        parser.Dispose();
    END TestSetGetDeleteSections;

    PROCEDURE TestReadErrors;
    VAR
        fh : ADTStream.MemoryStream;
        parser : DataConfig.Parser;
        PROCEDURE ParseString(str- : ARRAY OF CHAR) : INTEGER;
        BEGIN
            WriteToStream(fh, str);
            parser.Clear();
            RETURN parser.Read(fh);
        END ParseString;
    BEGIN
        DataConfig.InitParser(parser);
        IGNORE(fh.Open(0));

        (* Entry before any section *)
        Assert(ParseString(ER1) = 1, __LINE__);

        (* Unclosed section header *)
        Assert(ParseString(ER2) = 1, __LINE__);

        (* Duplicate section *)
        Assert(ParseString(ER3) = 2, __LINE__);

        (* Empty section name *)
        Assert(ParseString(ER4) = 1, __LINE__);

        (* Case-insensitive duplicate section *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[Section]"); fh.WriteNL;
        fh.WriteString("[SECTION]"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 2, __LINE__);

        (* Trailing non-whitespace after ']' *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[Section] extra"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 1, __LINE__);

        (* Error line number tracking after comments and blank lines *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("# comment"); fh.WriteNL;
        fh.WriteString("   "); fh.WriteNL;
        fh.WriteString("orphan=value"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 3, __LINE__);

        (* Empty key before '=' *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[Section]"); fh.WriteNL;
        fh.WriteString("=value"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 2, __LINE__);

        IGNORE(fh.Truncate(0));
        fh.WriteString("[Section]"); fh.WriteNL;
        fh.WriteString("   =value"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 2, __LINE__);

        (* Section containing '=' is rejected on the section line without polluting sections *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[sec=1]"); fh.WriteNL;
        fh.WriteString("k=v"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 1, __LINE__);
        Assert(parser.sections.Size() = 0, __LINE__);

        parser.Dispose();
        fh.Close();
    END TestReadErrors;

    PROCEDURE TestReadValid;
    VAR
        fh : ADTStream.MemoryStream;
        parser : DataConfig.Parser;
        value : String.STRING;
        res : BOOLEAN;
        PROCEDURE ParseString(str- : ARRAY OF CHAR) : INTEGER;
        BEGIN
            WriteToStream(fh, str);
            parser.Clear();
            RETURN parser.Read(fh);
        END ParseString;
    BEGIN
        value := NIL;
        DataConfig.InitParser(parser);
        IGNORE(fh.Open(0));

        (* Empty stream *)
        Assert(ParseString("") = 0, __LINE__);
        Assert(~parser.HasSection("section"), __LINE__);

        (* Single comments / sections / keys *)
        Assert(ParseString(OK1) = 0, __LINE__);
        Assert(ParseString(OK2) = 0, __LINE__);
        Assert(parser.HasSection("section"), __LINE__);

        Assert(ParseString(OK3) = 0, __LINE__);
        res := parser.Get(value, "section", "key without value");
        Assert(res & (value^ = ""), __LINE__);

        Assert(ParseString(OK4) = 0, __LINE__);
        res := parser.Get(value, "section", "key without value");
        Assert(res & (value^ = ""), __LINE__);

        Assert(ParseString(OK5) = 0, __LINE__);
        Assert(parser.HasSection("Section"), __LINE__);
        res := parser.Get(value, "Section", "key");
        Assert(res & (value^ = "value"), __LINE__);

        (* Comments (# and ;), blank lines, trailing spaces, trimming, '=' in value, duplicate key, multi-section *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("  # hash comment"); fh.WriteNL;
        fh.WriteString("  ; semicolon comment"); fh.WriteNL;
        fh.WriteString("   "); fh.WriteNL;
        fh.WriteString("  [First]   "); fh.WriteNL;
        fh.WriteString("  My Key  =  My Value  "); fh.WriteNL;
        fh.WriteString("dup = old"); fh.WriteNL;
        fh.WriteString("dup = new"); fh.WriteNL;
        fh.WriteString("expr = a=b=c"); fh.WriteNL;
        fh.WriteString("empty =   "); fh.WriteNL;
        fh.WriteString("[EmptySec]"); fh.WriteNL;
        fh.WriteString("[Second]"); fh.WriteNL;
        fh.WriteString("item = 42"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 0, __LINE__);

        Assert(parser.HasSection("first"), __LINE__);
        Assert(parser.HasSection("emptysec"), __LINE__);
        Assert(parser.HasSection("second"), __LINE__);
        res := parser.Get(value, "first", "my key"); Assert(res & (value^ = "My Value"), __LINE__);
        res := parser.Get(value, "first", "dup");    Assert(res & (value^ = "new"), __LINE__);
        res := parser.Get(value, "first", "expr");   Assert(res & (value^ = "a=b=c"), __LINE__);
        res := parser.Get(value, "first", "empty");  Assert(res & (value^ = ""), __LINE__);
        res := parser.Get(value, "second", "item");  Assert(res & (value^ = "42"), __LINE__);

        (* Read without Clear appends new sections *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[Third]"); fh.WriteNL;
        fh.WriteString("extra = ok"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        Assert(parser.Read(fh) = 0, __LINE__);
        Assert(parser.HasSection("first"), __LINE__);
        Assert(parser.HasSection("third"), __LINE__);
        res := parser.Get(value, "third", "extra"); Assert(res & (value^ = "ok"), __LINE__);

        (* Appending a stream with an existing section reports error on that line *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("[First]"); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        Assert(parser.Read(fh) = 1, __LINE__);

        String.Dispose(value);
        parser.Dispose();
        fh.Close();
    END TestReadValid;

    PROCEDURE TestWriteAndRoundTrip;
    VAR
        fh : ADTStream.MemoryStream;
        roStream : Type.Stream;
        parser, parsed : DataConfig.Parser;
        value : String.STRING;
        res : BOOLEAN;
    BEGIN
        value := NIL;
        DataConfig.InitParser(parser);
        IGNORE(fh.Open(0));

        (* Non-writeable stream returns FALSE *)
        Assert(~parser.Write(roStream), __LINE__);

        (* Empty parser writes 0 lines and returns TRUE *)
        Assert(parser.Write(fh), __LINE__);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        Assert(~fh.ReadLine(value), __LINE__);

        (* Original single-section write format check *)
        IGNORE(fh.Truncate(0));
        fh.WriteString("# This is a valid comments"); fh.WriteNL;
        fh.WriteString("[Section]"); fh.WriteNL;
        fh.WriteString("key=value"); fh.WriteNL;
        fh.WriteString("Long Key=Long Value"); fh.WriteNL;
        fh.WriteString("emptyvalue="); fh.WriteNL;

        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        parser.Clear();
        Assert(parser.Read(fh) = 0, __LINE__);

        IGNORE(fh.Truncate(0));
        Assert(parser.Write(fh), __LINE__);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        Assert(fh.ReadLine(value) & (value^ = "[section]"), __LINE__);
        Assert(fh.ReadLine(value) & (value^ = "emptyvalue = "), __LINE__);
        Assert(fh.ReadLine(value) & (value^ = "key = value"), __LINE__);
        Assert(fh.ReadLine(value) & (value^ = "long key = Long Value"), __LINE__);
        Assert(~fh.ReadLine(value), __LINE__);

        (* Multi-section write & round-trip: prefix-colliding names & empty section omitted *)
        parser.Clear();
        IGNORE(fh.Truncate(0));
        fh.WriteString("[EmptyOnly]"); fh.WriteNL;
        fh.WriteString("[Sec2]"); fh.WriteNL;
        fh.WriteString("k = v2"); fh.WriteNL;
        fh.WriteString("[Sec]"); fh.WriteNL;
        fh.WriteString("k = v1"); fh.WriteNL;
        fh.WriteString("[Alpha]"); fh.WriteNL;
        fh.WriteString("a = 1=2"); fh.WriteNL;
        fh.WriteString("b = "); fh.WriteNL;
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        Assert(parser.Read(fh) = 0, __LINE__);

        IGNORE(fh.Truncate(0));
        Assert(parser.Write(fh), __LINE__);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));

        (* Verify first section written is [alpha] (sorted order) and EmptyOnly is omitted *)
        Assert(fh.ReadLine(value) & (value^ = "[alpha]"), __LINE__);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));

        DataConfig.InitParser(parsed);
        Assert(parsed.Read(fh) = 0, __LINE__);
        Assert(~parsed.HasSection("emptyonly"), __LINE__);
        Assert(parsed.HasSection("alpha"), __LINE__);
        Assert(parsed.HasSection("sec"), __LINE__);
        Assert(parsed.HasSection("sec2"), __LINE__);
        res := parsed.Get(value, "alpha", "a"); Assert(res & (value^ = "1=2"), __LINE__);
        res := parsed.Get(value, "alpha", "b"); Assert(res & (value^ = ""), __LINE__);
        res := parsed.Get(value, "sec", "k");   Assert(res & (value^ = "v1"), __LINE__);
        res := parsed.Get(value, "sec2", "k");  Assert(res & (value^ = "v2"), __LINE__);
        parsed.Dispose();

        (* Write must not mutate parser entries: Get and a second Write still succeed *)
        res := parser.Get(value, "alpha", "a"); Assert(res & (value^ = "1=2"), __LINE__);
        res := parser.Get(value, "sec", "k");   Assert(res & (value^ = "v1"), __LINE__);
        res := parser.Get(value, "sec2", "k");  Assert(res & (value^ = "v2"), __LINE__);

        IGNORE(fh.Truncate(0));
        Assert(parser.Write(fh), __LINE__);
        IGNORE(fh.Seek(ADTStream.SeekSet, 0));
        DataConfig.InitParser(parsed);
        Assert(parsed.Read(fh) = 0, __LINE__);
        res := parsed.Get(value, "alpha", "a"); Assert(res & (value^ = "1=2"), __LINE__);
        res := parsed.Get(value, "alpha", "b"); Assert(res & (value^ = ""), __LINE__);
        res := parsed.Get(value, "sec", "k");   Assert(res & (value^ = "v1"), __LINE__);
        res := parsed.Get(value, "sec2", "k");  Assert(res & (value^ = "v2"), __LINE__);
        parsed.Dispose();

        (* Closed stream returns FALSE *)
        fh.Close();
        Assert(~parser.Write(fh), __LINE__);

        String.Dispose(value);
        parser.Dispose();
    END TestWriteAndRoundTrip;

BEGIN
    Testing.Begin(test, M);

    TestSetGetDeleteSections();
    TestReadErrors();
    TestReadValid();
    TestWriteAndRoundTrip();

    Testing.End(test);
END Run;

END TestDataConfig.
