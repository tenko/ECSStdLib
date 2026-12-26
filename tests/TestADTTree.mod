MODULE TestADTTree;
IN Std IMPORT Testing := O2Testing, Cardinal, String, S := ArrayOfChar;

IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT IntPair := ADTPair(INTEGER, INTEGER) IN Std;
IMPORT IntTree := ADTTree(INTEGER, Int.Compare) IN Std;
IMPORT DescTree := ADTTree(INTEGER, Int.ICompare) IN Std;
IMPORT PairTree := ADTTree(IntPair.Pair, IntPair.Compare) IN Std;
IMPORT ADTTree(String.STRING, String.Compare) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTTree";
    N50 = 50;

VAR
    dupCount, dispCount, dispSum : INTEGER;

PROCEDURE ComparePairKey(fl-, fr-, sl-, sr-: INTEGER): INTEGER;
BEGIN
    IGNORE(sl); IGNORE(sr);
    IF fl < fr THEN RETURN -1 END;
    IF fl > fr THEN RETURN 1 END;
    RETURN 0
END ComparePairKey;

PROCEDURE CountDuplicate(VAR dst: INTEGER; src-: INTEGER);
BEGIN
    INC(dupCount);
    dst := src
END CountDuplicate;

PROCEDURE CountDispose(VAR dst: INTEGER);
BEGIN
    INC(dispCount);
    INC(dispSum, dst);
    dst := -1
END CountDispose;

PROCEDURE ShuffleArray(VAR a: ARRAY OF INTEGER);
VAR i, j, tmp : INTEGER;
BEGIN
    i := INTEGER(LEN(a)) - 1;
    WHILE i >= 1 DO
        j := INTEGER(Cardinal.RandomRange(HUGECARD(i)));
        tmp := a[i];
        a[i] := a[j];
        a[j] := tmp;
        DEC(i)
    END;
END ShuffleArray;

PROCEDURE MakeKey(VAR buf: ARRAY OF CHAR; n: INTEGER);
BEGIN
    buf[0] := 'k';
    buf[1] := CHR(ORD('0') + (n DIV 10));
    buf[2] := CHR(ORD('0') + (n MOD 10));
    buf[3] := 00X;
END MakeKey;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE VerifyIntTreeOrder(VAR t: IntTree.Tree; expectedCount: INTEGER; id: LONGINT);
    VAR
        it : IntTree.Iterator;
        val, prev, count : INTEGER;
    BEGIN
        Assert(t.Size() = expectedCount, id);

        (* Forward traversal must be strictly ascending *)
        t.First(it);
        count := 0;
        prev := MIN(INTEGER);
        WHILE it.Next(val) DO
            IF count > 0 THEN Assert(val > prev, id) END;
            prev := val;
            INC(count);
        END;
        Assert(count = expectedCount, id);
        Assert(~it.Next(val), id);

        (* Reverse traversal must be strictly descending *)
        t.Last(it);
        count := 0;
        prev := MAX(INTEGER);
        WHILE it.Next(val) DO
            IF count > 0 THEN Assert(val < prev, id) END;
            prev := val;
            INC(count);
        END;
        Assert(count = expectedCount, id);
        Assert(~it.Next(val), id);
    END VerifyIntTreeOrder;

    PROCEDURE TestInitAndEmpty;
    VAR
        t : IntTree.Tree;
        it : IntTree.Iterator;
        val : INTEGER;
    BEGIN
        t.Init();
        Assert(t.Size() = 0, __LINE__);
        Assert(t.duplicate = IntTree.DefaultDuplicateElement, __LINE__);
        Assert(t.dispose = IntTree.DefaultDisposeElement, __LINE__);
        Assert(~t.HasElement(0), __LINE__);
        Assert(~t.Remove(0), __LINE__);

        t.First(it); Assert(~it.Next(val), __LINE__);
        t.Last(it); Assert(~it.Next(val), __LINE__);
        t.FindForward(it, 0); Assert(~it.Next(val), __LINE__);
        t.FindReverse(it, 0); Assert(~it.Next(val), __LINE__);

        (* Default callbacks directly *)
        val := 0;
        IntTree.DefaultDuplicateElement(val, 77);
        Assert(val = 77, __LINE__);
        IntTree.DefaultDisposeElement(val);
        Assert(val = 77, __LINE__);

        (* Dispose empty tree *)
        t.Dispose();
        Assert(t.Size() = 0, __LINE__);
    END TestInitAndEmpty;

    PROCEDURE TestSingleElement;
    VAR
        t : IntTree.Tree;
        it : IntTree.Iterator;
        val : INTEGER;
    BEGIN
        t.Init();
        t.Insert(42);
        Assert(t.Size() = 1, __LINE__);
        Assert(t.HasElement(42), __LINE__);
        Assert(~t.HasElement(41), __LINE__);
        Assert(~t.HasElement(43), __LINE__);

        (* Duplicate insert does not increase size *)
        t.Insert(42);
        Assert(t.Size() = 1, __LINE__);

        (* All iterator entry points on single node *)
        t.First(it);
        Assert(it.Next(val) & (val = 42), __LINE__);
        Assert(~it.Next(val), __LINE__);

        t.Last(it);
        Assert(it.Next(val) & (val = 42), __LINE__);
        Assert(~it.Next(val), __LINE__);

        t.FindForward(it, 42);
        Assert(it.Next(val) & (val = 42), __LINE__);
        Assert(~it.Next(val), __LINE__);
        t.FindForward(it, 99);
        Assert(~it.Next(val), __LINE__);

        t.FindReverse(it, 42);
        Assert(it.Next(val) & (val = 42), __LINE__);
        Assert(~it.Next(val), __LINE__);
        t.FindReverse(it, 99);
        Assert(~it.Next(val), __LINE__);

        (* Remove missing and existing root *)
        Assert(~t.Remove(99), __LINE__);
        Assert(t.Size() = 1, __LINE__);
        Assert(t.Remove(42), __LINE__);
        Assert(t.Size() = 0, __LINE__);
        Assert(~t.HasElement(42), __LINE__);
        Assert(~t.Remove(42), __LINE__);

        (* Re-insert and Dispose single node *)
        t.Insert(10);
        Assert((t.Size() = 1) & t.HasElement(10), __LINE__);
        t.Dispose();
        Assert((t.Size() = 0) & ~t.HasElement(10), __LINE__);
    END TestSingleElement;

    PROCEDURE TestIterators;
    VAR
        t : IntTree.Tree;
        it : IntTree.Iterator;
        i, val : INTEGER;
    BEGIN
        t.Init();
        (* Insert 0, 10, ..., 90 in mixed order *)
        t.Insert(50); t.Insert(20); t.Insert(80); t.Insert(10); t.Insert(30);
        t.Insert(70); t.Insert(90); t.Insert(0);  t.Insert(40); t.Insert(60);
        Assert(t.Size() = 10, __LINE__);

        (* Full forward *)
        t.First(it);
        FOR i := 0 TO 9 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        (* Full reverse *)
        t.Last(it);
        FOR i := 9 TO 0 BY -1 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        (* FindForward from min, middle, max, and missing *)
        t.FindForward(it, 0);
        FOR i := 0 TO 9 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.FindForward(it, 50);
        FOR i := 5 TO 9 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.FindForward(it, 90);
        Assert(it.Next(val) & (val = 90), __LINE__);
        Assert(~it.Next(val), __LINE__);

        t.FindForward(it, 55); Assert(~it.Next(val), __LINE__);
        t.FindForward(it, -1); Assert(~it.Next(val), __LINE__);
        t.FindForward(it, 100); Assert(~it.Next(val), __LINE__);

        (* FindReverse from max, middle, min, and missing *)
        t.FindReverse(it, 90);
        FOR i := 9 TO 0 BY -1 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.FindReverse(it, 50);
        FOR i := 5 TO 0 BY -1 DO
            Assert(it.Next(val) & (val = i * 10), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.FindReverse(it, 0);
        Assert(it.Next(val) & (val = 0), __LINE__);
        Assert(~it.Next(val), __LINE__);

        t.FindReverse(it, 55); Assert(~it.Next(val), __LINE__);
        t.FindReverse(it, -1); Assert(~it.Next(val), __LINE__);
        t.FindReverse(it, 100); Assert(~it.Next(val), __LINE__);

        t.Dispose();
    END TestIterators;

    PROCEDURE TestInsertRemovePatterns;
    VAR
        t : IntTree.Tree;
        i : INTEGER;
    BEGIN
        t.Init();

        (* Zig-zag insertion triggers left-right and right-left double rotations *)
        FOR i := 0 TO 9 DO
            t.Insert(i);
            t.Insert(19 - i);
        END;
        VerifyIntTreeOrder(t, 20, __LINE__);

        (* Remove middle/root-like elements (two-children nodes) first *)
        FOR i := 10 TO 19 DO
            Assert(t.Remove(i), __LINE__);
            Assert(~t.HasElement(i), __LINE__);
            VerifyIntTreeOrder(t, 19 - i + 10, __LINE__);
        END;
        FOR i := 9 TO 0 BY -1 DO
            Assert(t.Remove(i), __LINE__);
            Assert(~t.HasElement(i), __LINE__);
        END;
        Assert(t.Size() = 0, __LINE__);

        (* Descending insert + ascending remove *)
        FOR i := 15 TO 1 BY -1 DO t.Insert(i) END;
        VerifyIntTreeOrder(t, 15, __LINE__);
        FOR i := 1 TO 15 DO
            Assert(t.Remove(i), __LINE__);
            Assert(~t.Remove(i), __LINE__);
            VerifyIntTreeOrder(t, 15 - i, __LINE__);
        END;
        Assert(t.Size() = 0, __LINE__);

        (* Ascending insert + descending remove *)
        FOR i := 1 TO 15 DO t.Insert(i) END;
        VerifyIntTreeOrder(t, 15, __LINE__);
        FOR i := 15 TO 1 BY -1 DO
            Assert(t.Remove(i), __LINE__);
            VerifyIntTreeOrder(t, i - 1, __LINE__);
        END;

        t.Dispose();
    END TestInsertRemovePatterns;

    PROCEDURE TestCallbacks;
    VAR
        t : IntTree.Tree;
        i, expectedSum : INTEGER;
    BEGIN
        dupCount := 0; dispCount := 0; dispSum := 0;

        t.Init();
        t.duplicate := CountDuplicate;
        t.dispose := CountDispose;

        (* Insert 1..10 *)
        FOR i := 1 TO 10 DO t.Insert(i) END;
        Assert((dupCount = 10) & (dispCount = 0), __LINE__);

        (* Duplicate insert calls duplicate, does not increase size or call dispose *)
        t.Insert(5);
        Assert((t.Size() = 10) & (dupCount = 11) & (dispCount = 0), __LINE__);

        (* Remove missing element does not call dispose *)
        Assert(~t.Remove(99), __LINE__);
        Assert(dispCount = 0, __LINE__);

        (* Remove 4 elements (mix of internal/two-child and leaf nodes) *)
        Assert(t.Remove(4), __LINE__);
        Assert(t.Remove(8), __LINE__);
        Assert(t.Remove(1), __LINE__);
        Assert(t.Remove(6), __LINE__);
        Assert((t.Size() = 6) & (dispCount = 4) & (dispSum = 19), __LINE__);

        (* Dispose remaining 6 elements: 2+3+5+7+9+10 = 36, total sum = 55 *)
        t.Dispose();
        expectedSum := 55;
        Assert((t.Size() = 0) & (dispCount = 10) & (dispSum = expectedSum), __LINE__);

        (* Second Dispose on empty tree does not call dispose *)
        t.Dispose();
        Assert((dispCount = 10) & (dispSum = expectedSum), __LINE__);
    END TestCallbacks;

    PROCEDURE TestStringTree;
    VAR
        e, r : String.STRING;
        tree : ADTTree.Tree;
        it : ADTTree.Iterator;
        ret : BOOLEAN;
        key : ARRAY 8 OF CHAR;
        order : ARRAY N50 OF INTEGER;
        i, count : INTEGER;
        savedSeed : HUGECARD;
    BEGIN
        e := NIL; r := NIL;
        tree.Init();
        tree.duplicate := String.Duplicate;
        tree.dispose := String.Dispose;

        Assert(tree.Size() = 0, __LINE__);
        tree.Insert(String.S(e, "ab"));
        tree.Insert(String.S(e, "cd"));
        tree.Insert(String.S(e, "12"));
        Assert(tree.Size() = 3, __LINE__);
        Assert(tree.HasElement(String.S(e, "cd")), __LINE__);
        Assert(tree.Remove(String.S(e, "cd")), __LINE__);
        Assert(~tree.HasElement(String.S(e, "cd")), __LINE__);
        Assert(~tree.Remove(String.S(e, "cd")), __LINE__);
        tree.Insert(String.S(e, "cd"));

        (* Overwriting existing string keeps size 3 *)
        tree.Insert(String.S(e, "ab"));
        Assert(tree.Size() = 3, __LINE__);

        tree.First(it);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "12") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "ab") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "cd") = 0), __LINE__);
        ret := it.Next(r); Assert(~ret, __LINE__);

        tree.Last(it);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "cd") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "ab") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "12") = 0), __LINE__);
        ret := it.Next(r); Assert(~ret, __LINE__);

        tree.FindForward(it, String.S(e, "ab"));
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "ab") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "cd") = 0), __LINE__);
        ret := it.Next(r); Assert(~ret, __LINE__);

        tree.FindReverse(it, String.S(e, "ab"));
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "ab") = 0), __LINE__);
        ret := it.Next(r); Assert(ret & (S.Compare(r^, "12") = 0), __LINE__);
        ret := it.Next(r); Assert(~ret, __LINE__);
        tree.Dispose();

        (* 50-element String tree stress test with String.Duplicate/String.Dispose *)
        savedSeed := Cardinal.randomSeed;
        Cardinal.randomSeed := 0A5A55A5AH;
        FOR i := 0 TO N50 - 1 DO order[i] := i END;
        ShuffleArray(order);

        FOR i := 0 TO N50 - 1 DO
            MakeKey(key, order[i]);
            tree.Insert(String.S(e, key));
        END;
        Assert(tree.Size() = N50, __LINE__);

        (* Verify sorted forward traversal of all 50 strings *)
        tree.First(it);
        count := 0;
        WHILE it.Next(r) DO
            MakeKey(key, count);
            Assert(S.Compare(r^, key) = 0, __LINE__);
            INC(count);
        END;
        Assert(count = N50, __LINE__);

        (* Remove 25 strings in a different shuffled order, then Dispose remaining 25 *)
        ShuffleArray(order);
        FOR i := 0 TO 24 DO
            MakeKey(key, order[i]);
            Assert(tree.Remove(String.S(e, key)), __LINE__);
            Assert(~tree.HasElement(String.S(e, key)), __LINE__);
        END;
        Assert(tree.Size() = 25, __LINE__);
        FOR i := 25 TO N50 - 1 DO
            MakeKey(key, order[i]);
            Assert(tree.HasElement(String.S(e, key)), __LINE__);
        END;

        Cardinal.randomSeed := savedSeed;
        String.Dispose(e);
        tree.Dispose();
        Assert(tree.Size() = 0, __LINE__);
    END TestStringTree;

    PROCEDURE TestStress50;
    VAR
        t : IntTree.Tree;
        it : IntTree.Iterator;
        order, remOrder : ARRAY N50 OF INTEGER;
        present : ARRAY N50 OF BOOLEAN;
        i, val, expectedCount, expectedSum : INTEGER;
        savedSeed : HUGECARD;
    BEGIN
        savedSeed := Cardinal.randomSeed;

        (* Phase 1: Ascending insert 0..49, duplicate re-insert, remove evens then odds *)
        t.Init();
        FOR i := 0 TO N50 - 1 DO
            t.Insert(i);
            Assert(t.Size() = i + 1, __LINE__);
            Assert(t.HasElement(i), __LINE__);
        END;
        VerifyIntTreeOrder(t, N50, __LINE__);

        (* Re-insert all 50 duplicates *)
        FOR i := 0 TO N50 - 1 DO t.Insert(i) END;
        VerifyIntTreeOrder(t, N50, __LINE__);

        (* Remove even numbers 0, 2, ..., 48 *)
        expectedCount := N50;
        FOR i := 0 TO N50 - 1 BY 2 DO
            Assert(t.Remove(i), __LINE__);
            DEC(expectedCount);
            Assert(~t.HasElement(i), __LINE__);
            Assert(t.Size() = expectedCount, __LINE__);
        END;
        VerifyIntTreeOrder(t, 25, __LINE__);
        t.First(it);
        FOR i := 1 TO N50 - 1 BY 2 DO
            Assert(it.Next(val) & (val = i), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        (* Remove odd numbers in reverse order 49, 47, ..., 1 *)
        FOR i := N50 - 1 TO 1 BY -2 DO
            Assert(t.Remove(i), __LINE__);
            DEC(expectedCount);
            Assert(~t.HasElement(i), __LINE__);
            Assert(t.Size() = expectedCount, __LINE__);
        END;
        Assert(t.Size() = 0, __LINE__);
        VerifyIntTreeOrder(t, 0, __LINE__);
        t.Dispose();

        (* Phase 2: Descending insert 49..0, FindForward/FindReverse, Dispose full 50-node tree *)
        dupCount := 0; dispCount := 0; dispSum := 0;
        t.Init();
        t.duplicate := CountDuplicate;
        t.dispose := CountDispose;
        expectedSum := 0;
        FOR i := N50 - 1 TO 0 BY -1 DO
            t.Insert(i);
            INC(expectedSum, i);
        END;
        Assert((dupCount = N50) & (dispCount = 0), __LINE__);
        VerifyIntTreeOrder(t, N50, __LINE__);

        t.FindForward(it, 25);
        FOR i := 25 TO N50 - 1 DO
            Assert(it.Next(val) & (val = i), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.FindReverse(it, 25);
        FOR i := 25 TO 0 BY -1 DO
            Assert(it.Next(val) & (val = i), __LINE__);
        END;
        Assert(~it.Next(val), __LINE__);

        t.Dispose();
        Assert((t.Size() = 0) & (dispCount = N50) & (dispSum = expectedSum), __LINE__);

        (* Phase 3: Shuffled 50-element insert, partial remove, re-insert, full remove *)
        Cardinal.randomSeed := 13579BDFH;
        FOR i := 0 TO N50 - 1 DO
            order[i] := i;
            remOrder[i] := i;
            present[i] := FALSE;
        END;
        ShuffleArray(order);
        ShuffleArray(remOrder);

        t.Init();
        FOR i := 0 TO N50 - 1 DO
            t.Insert(order[i]);
            present[order[i]] := TRUE;
            Assert(t.Size() = i + 1, __LINE__);
            Assert(t.HasElement(order[i]), __LINE__);
        END;
        VerifyIntTreeOrder(t, N50, __LINE__);

        (* Remove first 25 in shuffled order *)
        expectedCount := N50;
        FOR i := 0 TO 24 DO
            Assert(t.Remove(remOrder[i]), __LINE__);
            present[remOrder[i]] := FALSE;
            DEC(expectedCount);
            Assert(t.Size() = expectedCount, __LINE__);
            Assert(~t.HasElement(remOrder[i]), __LINE__);
            Assert(~t.Remove(remOrder[i]), __LINE__);
        END;
        VerifyIntTreeOrder(t, 25, __LINE__);

        (* Verify exact membership of all 50 keys *)
        FOR i := 0 TO N50 - 1 DO
            Assert(t.HasElement(i) = present[i], __LINE__);
        END;

        (* Re-insert the 25 removed keys in reverse order *)
        FOR i := 24 TO 0 BY -1 DO
            t.Insert(remOrder[i]);
            present[remOrder[i]] := TRUE;
            INC(expectedCount);
            Assert(t.Size() = expectedCount, __LINE__);
        END;
        VerifyIntTreeOrder(t, N50, __LINE__);

        (* Remove all 50 keys in a new shuffled order, checking invariants periodically *)
        ShuffleArray(remOrder);
        FOR i := 0 TO N50 - 1 DO
            Assert(t.Remove(remOrder[i]), __LINE__);
            present[remOrder[i]] := FALSE;
            DEC(expectedCount);
            Assert(~t.HasElement(remOrder[i]), __LINE__);
            IF (i MOD 5) = 4 THEN
                VerifyIntTreeOrder(t, expectedCount, __LINE__);
            END;
        END;
        Assert(t.Size() = 0, __LINE__);
        VerifyIntTreeOrder(t, 0, __LINE__);

        t.Dispose();
        Cardinal.randomSeed := savedSeed;
    END TestStress50;

    PROCEDURE TestReplaceAndComparator;
    VAR
        pt : PairTree.Tree;
        pit : PairTree.Iterator;
        p, out : IntPair.Pair;
        dt : DescTree.Tree;
        dit : DescTree.Iterator;
        i, val : INTEGER;
    BEGIN
        (* Verify Insert replaces existing element payload when Compare returns 0 *)
        IntPair.compare := ComparePairKey;
        pt.Init();
        p.first := 10; p.second := 100; pt.Insert(p);
        p.first := 20; p.second := 200; pt.Insert(p);
        p.first := 30; p.second := 300; pt.Insert(p);
        Assert(pt.Size() = 3, __LINE__);

        p.first := 20; p.second := 999; pt.Insert(p);
        Assert(pt.Size() = 3, __LINE__);
        p.first := 20; p.second := 0;
        pt.FindForward(pit, p);
        Assert(pit.Next(out) & (out.first = 20) & (out.second = 999), __LINE__);
        Assert(pit.Next(out) & (out.first = 30) & (out.second = 300), __LINE__);
        Assert(~pit.Next(out), __LINE__);
        pt.Dispose();

        (* Verify custom inverse comparator ordering *)
        dt.Init();
        FOR i := 0 TO 9 DO dt.Insert(i) END;
        Assert(dt.Size() = 10, __LINE__);
        dt.First(dit);
        FOR i := 9 TO 0 BY -1 DO
            Assert(dit.Next(val) & (val = i), __LINE__);
        END;
        Assert(~dit.Next(val), __LINE__);
        dt.Last(dit);
        FOR i := 0 TO 9 DO
            Assert(dit.Next(val) & (val = i), __LINE__);
        END;
        Assert(~dit.Next(val), __LINE__);
        dt.Dispose();
    END TestReplaceAndComparator;

BEGIN
    Testing.Begin(test, M);

    TestInitAndEmpty();
    TestSingleElement();
    TestIterators();
    TestInsertRemovePatterns();
    TestCallbacks();
    TestStringTree();
    TestStress50();
    TestReplaceAndComparator();

    Testing.End(test);
END Run;

END TestADTTree.
