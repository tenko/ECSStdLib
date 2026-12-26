MODULE TestADTVector;
IN Std IMPORT Testing := O2Testing, Cardinal, String;
IMPORT IntPair := ADTPair(INTEGER, INTEGER) IN Std;
IMPORT ADTVector(INTEGER) IN Std;
IMPORT StrVector := ADTVector(String.STRING) IN Std;
IMPORT PairVector := ADTVector(IntPair.Pair) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTVector";

VAR
    dupCount, dispCount, dispSum : INTEGER;

PROCEDURE Compare(left-, right-: INTEGER): INTEGER;
BEGIN
    IF left < right THEN RETURN -1 END;
    IF left > right THEN RETURN 1 END;
    RETURN 0
END Compare;

PROCEDURE CompareDesc(left-, right-: INTEGER): INTEGER;
BEGIN
    IF left < right THEN RETURN 1 END;
    IF left > right THEN RETURN -1 END;
    RETURN 0
END CompareDesc;

PROCEDURE CompareInvalid(left-, right-: INTEGER): INTEGER;
BEGIN
    IF left = right THEN RETURN 0 END;
    RETURN 2
END CompareInvalid;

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

PROCEDURE ComparePair(left-, right-: IntPair.Pair): INTEGER;
BEGIN
    IF left.first < right.first THEN RETURN -1 END;
    IF left.first > right.first THEN RETURN 1 END;
    IF left.second < right.second THEN RETURN -1 END;
    IF left.second > right.second THEN RETURN 1 END;
    RETURN 0
END ComparePair;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestInitClearDispose;
    VAR
        v : ADTVector.Vector;
        ival : INTEGER;
    BEGIN
        (* Init clamps size below INIT_SIZE (4) *)
        v.Init(1);
        Assert(v.storage # NIL, __LINE__);
        Assert(v.Size() = 0, __LINE__);
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.duplicate = ADTVector.DefaultDuplicateElement, __LINE__);
        Assert(v.dispose = ADTVector.DefaultDisposeElement, __LINE__);
        v.Dispose();
        Assert(v.storage = NIL, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        v.Init(3);
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.Size() = 0, __LINE__);
        v.Dispose();

        v.Init(4);
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.Size() = 0, __LINE__);
        v.Dispose();

        (* Init above INIT_SIZE keeps requested capacity *)
        v.Init(10);
        Assert(v.Capacity() = 10, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Clear on empty vector preserves capacity *)
        v.Clear();
        Assert(v.Size() = 0, __LINE__);
        Assert(v.Capacity() = 10, __LINE__);

        (* Clear on non-empty vector resets size and preserves capacity *)
        v.Append(10); v.Append(20); v.Append(30);
        Assert(v.Size() = 3, __LINE__);
        v.Clear();
        Assert(v.Size() = 0, __LINE__);
        Assert(v.Capacity() = 10, __LINE__);
        Assert(~v.Pop(ival), __LINE__);

        (* Default callbacks directly *)
        ival := 0;
        ADTVector.DefaultDuplicateElement(ival, 42);
        Assert(ival = 42, __LINE__);
        ADTVector.DefaultDisposeElement(ival);
        Assert(ival = 42, __LINE__);

        v.Dispose();
        Assert(v.storage = NIL, __LINE__);
        Assert(v.Size() = 0, __LINE__);
    END TestInitClearDispose;

    PROCEDURE TestAccessAndPop;
    VAR
        v : ADTVector.Vector;
        i, ival : INTEGER;
        ret : BOOLEAN;
    BEGIN
        v.Init(4);
        Assert(~v.Pop(ival), __LINE__);

        (* Fill up to initial capacity without growing *)
        FOR i := 0 TO 3 DO v.Append(i * 10) END;
        Assert(v.Size() = 4, __LINE__);
        Assert(v.Capacity() = 4, __LINE__);

        (* Trigger capacity doubling on 5th and 9th elements *)
        v.Append(40);
        Assert(v.Size() = 5, __LINE__);
        Assert(v.Capacity() = 8, __LINE__);
        FOR i := 5 TO 8 DO v.Append(i * 10) END;
        Assert(v.Size() = 9, __LINE__);
        Assert(v.Capacity() = 16, __LINE__);

        (* Verify At and Get across all indices *)
        FOR i := 0 TO 8 DO
            Assert(v.At(i) = i * 10, __LINE__);
            ival := -1;
            v.Get(i, ival);
            Assert(ival = i * 10, __LINE__);
        END;

        (* Set first, middle, and last elements *)
        v.Set(0, 100);
        v.Set(4, 444);
        v.Set(8, 888);
        Assert(v.Size() = 9, __LINE__);
        Assert(v.At(0) = 100, __LINE__);
        Assert(v.At(1) = 10, __LINE__);
        Assert(v.At(4) = 444, __LINE__);
        Assert(v.At(7) = 70, __LINE__);
        Assert(v.At(8) = 888, __LINE__);
        v.Get(4, ival);
        Assert(ival = 444, __LINE__);

        (* Pop all elements in LIFO order *)
        ret := v.Pop(ival); Assert(ret & (ival = 888), __LINE__);
        Assert(v.Size() = 8, __LINE__);
        FOR i := 7 TO 1 BY -1 DO
            ret := v.Pop(ival);
            IF i = 4 THEN
                Assert(ret & (ival = 444), __LINE__);
            ELSE
                Assert(ret & (ival = i * 10), __LINE__);
            END;
            Assert(v.Size() = i, __LINE__);
        END;
        ret := v.Pop(ival); Assert(ret & (ival = 100), __LINE__);
        Assert(v.Size() = 0, __LINE__);
        Assert(v.Capacity() = 16, __LINE__);
        ret := v.Pop(ival); Assert(~ret, __LINE__);

        v.Dispose();
    END TestAccessAndPop;

    PROCEDURE TestReserveAndShrink;
    VAR
        v : ADTVector.Vector;
        i, ival : INTEGER;
    BEGIN
        v.Init(4);
        Assert(v.Capacity() = 4, __LINE__);

        (* Reserve <= current capacity is a no-op *)
        v.Reserve(1);
        Assert(v.Capacity() = 4, __LINE__);
        v.Reserve(4);
        Assert(v.Capacity() = 4, __LINE__);

        (* Reserve on empty vector grows by powers of 2 *)
        v.Reserve(5);
        Assert(v.Capacity() = 8, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Multi-step doubling on empty vector *)
        v.Reserve(25);
        Assert(v.Capacity() = 32, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Shrink on empty vector returns to INIT_SIZE (4) *)
        v.Shrink();
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Shrink when already at INIT_SIZE and empty keeps INIT_SIZE *)
        v.Shrink();
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Reserve on non-empty vector preserves elements *)
        FOR i := 0 TO 4 DO v.Append(i + 1) END;
        Assert(v.Size() = 5, __LINE__);
        Assert(v.Capacity() = 8, __LINE__);

        v.Reserve(8);
        Assert(v.Capacity() = 8, __LINE__);
        v.Reserve(20);
        Assert(v.Capacity() = 32, __LINE__);
        Assert(v.Size() = 5, __LINE__);
        FOR i := 0 TO 4 DO Assert(v.At(i) = i + 1, __LINE__) END;

        (* Shrink with non-power-of-two size: 32 -> 16 -> 8 -> 4 (< 5) -> 8 *)
        v.Shrink();
        Assert(v.Capacity() = 8, __LINE__);
        Assert(v.Size() = 5, __LINE__);
        FOR i := 0 TO 4 DO Assert(v.At(i) = i + 1, __LINE__) END;

        (* Shrink does nothing when cap <= last + 1 (last = 7, cap = 8) *)
        v.Append(6); v.Append(7);
        Assert(v.Size() = 7, __LINE__);
        v.Shrink();
        Assert(v.Capacity() = 8, __LINE__);

        (* Shrink does nothing when full (last = 8, cap = 8) *)
        v.Append(8);
        Assert(v.Size() = 8, __LINE__);
        v.Shrink();
        Assert(v.Capacity() = 8, __LINE__);

        (* Exact power-of-two shrink: cap = 16, last = 8 -> cap = 8 *)
        v.Reserve(16);
        Assert(v.Capacity() = 16, __LINE__);
        v.Shrink();
        Assert(v.Capacity() = 8, __LINE__);
        Assert(v.Size() = 8, __LINE__);
        FOR i := 0 TO 7 DO Assert(v.At(i) = i + 1, __LINE__) END;

        (* Shrink to exact INIT_SIZE with 4 elements *)
        FOR i := 0 TO 3 DO IGNORE(v.Pop(ival)) END;
        Assert(v.Size() = 4, __LINE__);
        v.Shrink();
        Assert(v.Capacity() = 4, __LINE__);
        FOR i := 0 TO 3 DO Assert(v.At(i) = i + 1, __LINE__) END;

        (* Shrink down to INIT_SIZE with 3 elements from large capacity *)
        IGNORE(v.Pop(ival));
        v.Reserve(32);
        Assert(v.Capacity() = 32, __LINE__);
        v.Shrink();
        Assert(v.Capacity() = 4, __LINE__);
        Assert(v.Size() = 3, __LINE__);
        FOR i := 0 TO 2 DO Assert(v.At(i) = i + 1, __LINE__) END;
        v.Dispose();

        (* Non-power-of-two initial capacity shrink *)
        v.Init(10);
        FOR i := 0 TO 4 DO v.Append(i * 3) END;
        v.Shrink();
        Assert(v.Capacity() = 5, __LINE__);
        Assert(v.Size() = 5, __LINE__);
        FOR i := 0 TO 4 DO Assert(v.At(i) = i * 3, __LINE__) END;
        v.Dispose();
    END TestReserveAndShrink;

    PROCEDURE TestReverseAndShuffle;
    VAR
        v : ADTVector.Vector;
        i : INTEGER;
        savedSeed : HUGECARD;
        changed : BOOLEAN;
    BEGIN
        v.Init(4);

        (* Reverse on empty vector *)
        v.Reverse();
        Assert(v.Size() = 0, __LINE__);

        (* Reverse on 1 element *)
        v.Append(7);
        v.Reverse();
        Assert((v.Size() = 1) & (v.At(0) = 7), __LINE__);

        (* Reverse on 2 elements *)
        v.Append(9);
        v.Reverse();
        Assert((v.At(0) = 9) & (v.At(1) = 7), __LINE__);

        (* Reverse on odd length (5 elements) *)
        v.Clear();
        FOR i := 1 TO 5 DO v.Append(i) END;
        v.Reverse();
        FOR i := 0 TO 4 DO Assert(v.At(i) = 5 - i, __LINE__) END;
        (* Reversing twice restores order *)
        v.Reverse();
        FOR i := 0 TO 4 DO Assert(v.At(i) = i + 1, __LINE__) END;

        (* Reverse on even length (6 elements) *)
        v.Append(6);
        v.Reverse();
        FOR i := 0 TO 5 DO Assert(v.At(i) = 6 - i, __LINE__) END;

        (* Shuffle on empty and single-element vectors *)
        v.Clear();
        v.Shuffle();
        Assert(v.Size() = 0, __LINE__);

        v.Append(99);
        v.Shuffle();
        Assert((v.Size() = 1) & (v.At(0) = 99), __LINE__);

        (* Shuffle on 20 elements preserves multiset and permutes order *)
        savedSeed := Cardinal.randomSeed;
        Cardinal.randomSeed := 12345678H;
        v.Clear();
        FOR i := 0 TO 19 DO v.Append(i) END;
        v.Shuffle();
        Assert(v.Size() = 20, __LINE__);
        changed := FALSE;
        FOR i := 0 TO 19 DO
            IF v.At(i) # i THEN changed := TRUE END;
        END;
        Assert(changed, __LINE__);
        v.Sort(Compare);
        FOR i := 0 TO 19 DO Assert(v.At(i) = i, __LINE__) END;
        Cardinal.randomSeed := savedSeed;

        v.Dispose();
    END TestReverseAndShuffle;

    PROCEDURE TestSort;
    VAR
        v : ADTVector.Vector;
        i, ival : INTEGER;
        ret : BOOLEAN;
        savedSeed : HUGECARD;
    BEGIN
        v.Init(4);

        (* Sort empty vector *)
        v.Sort(Compare);
        Assert(v.Size() = 0, __LINE__);

        (* Sort single element *)
        v.Append(42);
        v.Sort(Compare);
        Assert((v.Size() = 1) & (v.At(0) = 42), __LINE__);

        (* Sort 2 elements: sorted and reversed *)
        v.Append(100);
        v.Sort(Compare);
        Assert((v.At(0) = 42) & (v.At(1) = 100), __LINE__);
        v.Reverse();
        v.Sort(Compare);
        Assert((v.At(0) = 42) & (v.At(1) = 100), __LINE__);

        (* Sort standard unsorted sequence *)
        v.Clear();
        v.Append(4); v.Append(1); v.Append(8); v.Append(5); v.Append(6);
        v.Append(2); v.Append(9); v.Append(0); v.Append(7); v.Append(3);
        v.Sort(Compare);
        FOR i := 9 TO 0 BY -1 DO
            ret := v.Pop(ival);
            Assert(ret & (ival = i), __LINE__);
        END;
        Assert(~v.Pop(ival), __LINE__);
        Assert(v.Size() = 0, __LINE__);

        (* Sort already sorted and reverse-sorted sequences *)
        FOR i := 0 TO 15 DO v.Append(i - 8) END;
        v.Sort(Compare);
        FOR i := 0 TO 15 DO Assert(v.At(i) = i - 8, __LINE__) END;

        v.Reverse();
        v.Sort(Compare);
        FOR i := 0 TO 15 DO Assert(v.At(i) = i - 8, __LINE__) END;

        (* Sort descending with custom comparator *)
        v.Sort(CompareDesc);
        FOR i := 0 TO 15 DO Assert(v.At(i) = 7 - i, __LINE__) END;

        (* Sort all-equal elements *)
        v.Clear();
        FOR i := 0 TO 7 DO v.Append(5) END;
        v.Sort(Compare);
        Assert(v.Size() = 8, __LINE__);
        FOR i := 0 TO 7 DO Assert(v.At(i) = 5, __LINE__) END;

        (* Sort with many duplicates *)
        v.Clear();
        v.Append(3); v.Append(1); v.Append(2); v.Append(3); v.Append(0);
        v.Append(2); v.Append(1); v.Append(3); v.Append(0); v.Append(1);
        v.Sort(Compare);
        Assert((v.At(0) = 0) & (v.At(1) = 0), __LINE__);
        Assert((v.At(2) = 1) & (v.At(3) = 1) & (v.At(4) = 1), __LINE__);
        Assert((v.At(5) = 2) & (v.At(6) = 2), __LINE__);
        Assert((v.At(7) = 3) & (v.At(8) = 3) & (v.At(9) = 3), __LINE__);

        (* Sort larger shuffled vector *)
        savedSeed := Cardinal.randomSeed;
        Cardinal.randomSeed := 0CAFEBABEH;
        v.Clear();
        FOR i := 0 TO 49 DO v.Append(i) END;
        v.Shuffle();
        v.Sort(Compare);
        FOR i := 0 TO 49 DO Assert(v.At(i) = i, __LINE__) END;
        Cardinal.randomSeed := savedSeed;

        v.Dispose();
    END TestSort;

    PROCEDURE TestFindAndBisect;
    VAR
        v : ADTVector.Vector;
        i : INTEGER;
        idx : LENGTH;
    BEGIN
        v.Init(4);

        (* Empty vector *)
        Assert(v.Find(Compare, 0) = -1, __LINE__);
        Assert(v.BisectLeft(Compare, 0) = 0, __LINE__);
        Assert(v.BisectRight(Compare, 0) = 0, __LINE__);

        (* Single element *)
        v.Append(10);
        Assert(v.Find(Compare, 10) = 0, __LINE__);
        Assert(v.Find(Compare, 5) = -1, __LINE__);
        Assert(v.Find(Compare, 15) = -1, __LINE__);
        Assert(v.BisectLeft(Compare, 5) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 10) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 15) = 1, __LINE__);
        Assert(v.BisectRight(Compare, 5) = 0, __LINE__);
        Assert(v.BisectRight(Compare, 10) = 1, __LINE__);
        Assert(v.BisectRight(Compare, 15) = 1, __LINE__);

        (* Invalid comparator value hits ELSE branch in Find *)
        Assert(v.Find(CompareInvalid, 10) = 0, __LINE__);
        Assert(v.Find(CompareInvalid, 99) = -1, __LINE__);

        (* Distinct sorted elements: 0, 2, 4, ..., 18 *)
        v.Clear();
        FOR i := 0 TO 9 DO v.Append(i * 2) END;
        FOR i := 0 TO 9 DO
            Assert(v.Find(Compare, i * 2) = i, __LINE__);
            Assert(v.Find(Compare, i * 2 + 1) = -1, __LINE__);
        END;
        Assert(v.Find(Compare, -1) = -1, __LINE__);
        Assert(v.Find(Compare, 20) = -1, __LINE__);

        Assert(v.BisectLeft(Compare, -5) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 0) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 7) = 4, __LINE__);
        Assert(v.BisectLeft(Compare, 8) = 4, __LINE__);
        Assert(v.BisectLeft(Compare, 9) = 5, __LINE__);
        Assert(v.BisectLeft(Compare, 18) = 9, __LINE__);
        Assert(v.BisectLeft(Compare, 19) = 10, __LINE__);

        Assert(v.BisectRight(Compare, -5) = 0, __LINE__);
        Assert(v.BisectRight(Compare, 0) = 1, __LINE__);
        Assert(v.BisectRight(Compare, 7) = 4, __LINE__);
        Assert(v.BisectRight(Compare, 8) = 5, __LINE__);
        Assert(v.BisectRight(Compare, 9) = 5, __LINE__);
        Assert(v.BisectRight(Compare, 18) = 10, __LINE__);
        Assert(v.BisectRight(Compare, 19) = 10, __LINE__);

        (* Sorted elements with duplicates: [1, 2, 2, 2, 4, 5, 5] *)
        v.Clear();
        v.Append(1); v.Append(2); v.Append(2); v.Append(2);
        v.Append(4); v.Append(5); v.Append(5);
        idx := v.Find(Compare, 2);
        Assert((idx >= 1) & (idx <= 3) & (v.At(idx) = 2), __LINE__);
        Assert(v.Find(Compare, 3) = -1, __LINE__);

        Assert(v.BisectLeft(Compare, 0) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 1) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 2) = 1, __LINE__);
        Assert(v.BisectLeft(Compare, 3) = 4, __LINE__);
        Assert(v.BisectLeft(Compare, 4) = 4, __LINE__);
        Assert(v.BisectLeft(Compare, 5) = 5, __LINE__);
        Assert(v.BisectLeft(Compare, 6) = 7, __LINE__);

        Assert(v.BisectRight(Compare, 0) = 0, __LINE__);
        Assert(v.BisectRight(Compare, 1) = 1, __LINE__);
        Assert(v.BisectRight(Compare, 2) = 4, __LINE__);
        Assert(v.BisectRight(Compare, 3) = 4, __LINE__);
        Assert(v.BisectRight(Compare, 4) = 5, __LINE__);
        Assert(v.BisectRight(Compare, 5) = 7, __LINE__);
        Assert(v.BisectRight(Compare, 6) = 7, __LINE__);

        (* All-equal elements: [3, 3, 3, 3] *)
        v.Clear();
        FOR i := 0 TO 3 DO v.Append(3) END;
        Assert(v.BisectLeft(Compare, 2) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 3) = 0, __LINE__);
        Assert(v.BisectLeft(Compare, 4) = 4, __LINE__);
        Assert(v.BisectRight(Compare, 2) = 0, __LINE__);
        Assert(v.BisectRight(Compare, 3) = 4, __LINE__);
        Assert(v.BisectRight(Compare, 4) = 4, __LINE__);

        v.Dispose();
    END TestFindAndBisect;

    PROCEDURE TestHeap;
    VAR
        v : ADTVector.Vector;
        i, ival, prev : INTEGER;
        ret : BOOLEAN;
    BEGIN
        v.Init(4);

        (* Empty heap operations *)
        v.Heapify(Compare);
        Assert(v.Size() = 0, __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Single-element Heapify and HeapPop (size = 1 branch) *)
        v.Append(42);
        v.Heapify(Compare);
        Assert((v.Size() = 1) & (v.At(0) = 42), __LINE__);
        ret := v.HeapPop(Compare, ival);
        Assert(ret & (ival = 42) & (v.Size() = 0), __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Two-element Heapify *)
        v.Append(1); v.Append(5);
        v.Heapify(Compare);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 5), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 1), __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Direct HeapSiftDown tests *)
        (* Only left child: swap and no-swap *)
        v.Clear();
        v.Append(1); v.Append(5);
        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 5) & (v.At(1) = 1), __LINE__);
        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 5) & (v.At(1) = 1), __LINE__);
        (* Leaf node *)
        v.HeapSiftDown(Compare, 1);
        Assert((v.At(0) = 5) & (v.At(1) = 1), __LINE__);

        (* Both children: left largest, right largest, parent largest *)
        v.Clear();
        v.Append(1); v.Append(10); v.Append(5);
        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 10) & (v.At(1) = 1) & (v.At(2) = 5), __LINE__);

        v.Clear();
        v.Append(1); v.Append(5); v.Append(10);
        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 10) & (v.At(1) = 5) & (v.At(2) = 1), __LINE__);

        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 10) & (v.At(1) = 5) & (v.At(2) = 1), __LINE__);

        (* Multi-level sift down and non-root subtree sift down *)
        v.Clear();
        v.Append(100); v.Append(50); v.Append(40);
        v.Append(20); v.Append(30); v.Append(10); v.Append(15);
        v.Set(0, 1);
        v.HeapSiftDown(Compare, 0);
        Assert((v.At(0) = 50) & (v.At(1) = 30) & (v.At(4) = 1), __LINE__);
        v.Set(2, 5);
        v.HeapSiftDown(Compare, 2);
        Assert((v.At(2) = 15) & (v.At(6) = 5), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 50), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 30), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 20), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 15), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 10), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 5), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 1), __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* HeapInsert with duplicates and capacity growth *)
        v.Clear();
        v.HeapInsert(Compare, 4); v.HeapInsert(Compare, 10);
        v.HeapInsert(Compare, 2); v.HeapInsert(Compare, 5);
        v.HeapInsert(Compare, 12); v.HeapInsert(Compare, 3);
        v.HeapInsert(Compare, 10); v.HeapInsert(Compare, 12);
        Assert(v.Size() = 8, __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 12), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 12), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 10), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 10), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 5), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 4), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 3), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 2), __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Interleaved HeapInsert and HeapPop *)
        v.HeapInsert(Compare, 10);
        v.HeapInsert(Compare, 30);
        v.HeapInsert(Compare, 20);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 30), __LINE__);
        v.HeapInsert(Compare, 25);
        v.HeapInsert(Compare, 5);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 25), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 20), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 10), __LINE__);
        ret := v.HeapPop(Compare, ival); Assert(ret & (ival = 5), __LINE__);
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Heapify on unsorted sequence with duplicates *)
        v.Clear();
        v.Append(4); v.Append(10); v.Append(2); v.Append(5);
        v.Append(12); v.Append(3); v.Append(5); v.Append(1);
        v.Heapify(Compare);
        prev := MAX(INTEGER);
        FOR i := 0 TO 7 DO
            ret := v.HeapPop(Compare, ival);
            Assert(ret & (ival <= prev), __LINE__);
            prev := ival;
        END;
        Assert(~v.HeapPop(Compare, ival), __LINE__);

        (* Min-heap using CompareDesc *)
        v.Clear();
        v.HeapInsert(CompareDesc, 4); v.HeapInsert(CompareDesc, 10);
        v.HeapInsert(CompareDesc, 2); v.HeapInsert(CompareDesc, 5);
        v.HeapInsert(CompareDesc, 12); v.HeapInsert(CompareDesc, 3);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 2), __LINE__);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 3), __LINE__);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 4), __LINE__);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 5), __LINE__);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 10), __LINE__);
        ret := v.HeapPop(CompareDesc, ival); Assert(ret & (ival = 12), __LINE__);
        Assert(~v.HeapPop(CompareDesc, ival), __LINE__);

        v.Dispose();
    END TestHeap;

    PROCEDURE TestCallbacks;
    VAR
        v : ADTVector.Vector;
        ival : INTEGER;
    BEGIN
        dupCount := 0; dispCount := 0; dispSum := 0;

        v.Init(4);
        v.duplicate := CountDuplicate;
        v.dispose := CountDispose;

        (* Append invokes duplicate *)
        v.Append(10); v.Append(20); v.Append(30);
        Assert((dupCount = 3) & (dispCount = 0), __LINE__);

        (* Set invokes duplicate *)
        v.Set(1, 25);
        Assert((dupCount = 4) & (dispCount = 0), __LINE__);

        (* HeapInsert invokes duplicate via Append *)
        v.HeapInsert(Compare, 15);
        Assert((dupCount = 5) & (dispCount = 0), __LINE__);

        (* Structural operations do not call duplicate or dispose *)
        v.Reserve(16);
        v.Reverse();
        v.Shuffle();
        v.Sort(Compare);
        v.Shrink();
        Assert((dupCount = 5) & (dispCount = 0), __LINE__);

        (* Pop transfers ownership and does not call dispose *)
        Assert(v.Pop(ival) & (ival = 30), __LINE__);
        Assert(dispCount = 0, __LINE__);

        (* Clear disposes only remaining active elements: 10, 15, 25 *)
        v.Clear();
        Assert((dispCount = 3) & (dispSum = 50), __LINE__);

        (* Second Clear on empty vector does not call dispose *)
        v.Clear();
        Assert((dispCount = 3) & (dispSum = 50), __LINE__);

        (* Dispose disposes remaining active elements *)
        v.Append(7); v.Append(8); v.Append(9);
        v.Heapify(Compare);
        Assert((dupCount = 8) & (dispCount = 3), __LINE__);
        Assert(v.HeapPop(Compare, ival) & (ival = 9), __LINE__);
        Assert(dispCount = 3, __LINE__);
        v.Dispose();
        Assert((dispCount = 5) & (dispSum = 65), __LINE__);
    END TestCallbacks;

    PROCEDURE TestStringVector;
    VAR
        vs : StrVector.Vector;
        tmp, s, popped : String.STRING;
    BEGIN
        tmp := NIL; s := NIL; popped := NIL;

        vs.Init(4);
        vs.duplicate := String.Duplicate;
        vs.dispose := String.Dispose;

        (* Reusing a single temp string proves deep duplication *)
        vs.Append(String.S(tmp, "delta"));
        vs.Append(String.S(tmp, "alpha"));
        vs.Append(String.S(tmp, "charlie"));
        vs.Append(String.S(tmp, "bravo"));
        vs.Append(String.S(tmp, "echo"));
        String.Assign(tmp, "mutated");

        Assert(vs.Size() = 5, __LINE__);
        Assert(vs.Capacity() = 8, __LINE__);
        s := vs.At(0); Assert(s^ = "delta", __LINE__);
        vs.Get(1, s); Assert(s^ = "alpha", __LINE__);

        (* Set updates element in place with shorter and longer strings *)
        vs.Set(4, String.S(tmp, "foxtrot-extended"));
        s := vs.At(4); Assert(s^ = "foxtrot-extended", __LINE__);
        vs.Set(4, String.S(tmp, "echo"));
        s := vs.At(4); Assert(s^ = "echo", __LINE__);

        (* Reserve, Shrink, Sort, Find, Bisect, Reverse *)
        vs.Reserve(16);
        Assert(vs.Capacity() = 16, __LINE__);
        vs.Shrink();
        Assert(vs.Capacity() = 8, __LINE__);

        vs.Sort(String.Compare);
        s := vs.At(0); Assert(s^ = "alpha", __LINE__);
        s := vs.At(1); Assert(s^ = "bravo", __LINE__);
        s := vs.At(2); Assert(s^ = "charlie", __LINE__);
        s := vs.At(3); Assert(s^ = "delta", __LINE__);
        s := vs.At(4); Assert(s^ = "echo", __LINE__);

        Assert(vs.Find(String.Compare, String.S(tmp, "charlie")) = 2, __LINE__);
        Assert(vs.Find(String.Compare, String.S(tmp, "zulu")) = -1, __LINE__);
        Assert(vs.BisectLeft(String.Compare, String.S(tmp, "charlie")) = 2, __LINE__);
        Assert(vs.BisectRight(String.Compare, String.S(tmp, "charlie")) = 3, __LINE__);

        vs.Reverse();
        s := vs.At(0); Assert(s^ = "echo", __LINE__);
        s := vs.At(4); Assert(s^ = "alpha", __LINE__);

        (* Clear disposes all strings and allows reuse *)
        vs.Clear();
        Assert(vs.Size() = 0, __LINE__);
        vs.Append(String.S(tmp, "one"));
        vs.Append(String.S(tmp, "two"));

        (* Pop transfers ownership; popped string remains valid after Dispose *)
        Assert(vs.Pop(popped), __LINE__);
        Assert((popped # NIL) & (popped^ = "two"), __LINE__);
        vs.Dispose();
        Assert(popped^ = "two", __LINE__);

        String.Dispose(popped);
        String.Dispose(tmp);
    END TestStringVector;

    PROCEDURE TestPairVector;
    VAR
        vp : PairVector.Vector;
        p, out : IntPair.Pair;
    BEGIN
        vp.Init(4);
        p.first := 2; p.second := 20; vp.Append(p);
        p.first := 1; p.second := 30; vp.Append(p);
        p.first := 2; p.second := 10; vp.Append(p);
        p.first := 1; p.second := 10; vp.Append(p);
        p.first := 3; p.second := 5;  vp.Append(p);

        (* Verify multi-field record copy across Reserve and Shrink *)
        vp.Reserve(16);
        Assert((vp.Size() = 5) & (vp.Capacity() = 16), __LINE__);
        vp.Shrink();
        Assert((vp.Size() = 5) & (vp.Capacity() = 8), __LINE__);

        vp.Sort(ComparePair);
        out := vp.At(0); Assert((out.first = 1) & (out.second = 10), __LINE__);
        vp.Get(1, out);  Assert((out.first = 1) & (out.second = 30), __LINE__);
        out := vp.At(2); Assert((out.first = 2) & (out.second = 10), __LINE__);
        out := vp.At(3); Assert((out.first = 2) & (out.second = 20), __LINE__);
        out := vp.At(4); Assert((out.first = 3) & (out.second = 5), __LINE__);

        p.first := 2; p.second := 10;
        Assert(vp.Find(ComparePair, p) = 2, __LINE__);

        p.first := 0; p.second := 99;
        vp.Set(0, p);
        out := vp.At(0); Assert((out.first = 0) & (out.second = 99), __LINE__);

        vp.Heapify(ComparePair);
        Assert(vp.HeapPop(ComparePair, out) & (out.first = 3) & (out.second = 5), __LINE__);
        Assert(vp.HeapPop(ComparePair, out) & (out.first = 2) & (out.second = 20), __LINE__);

        vp.Dispose();
    END TestPairVector;

BEGIN
    Testing.Begin(test, M);

    TestInitClearDispose();
    TestAccessAndPop();
    TestReserveAndShrink();
    TestReverseAndShuffle();
    TestSort();
    TestFindAndBisect();
    TestHeap();
    TestCallbacks();
    TestStringVector();
    TestPairVector();

    Testing.End(test);
END Run;

END TestADTVector.
