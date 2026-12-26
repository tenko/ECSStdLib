MODULE TestADTSet;
IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, String;

IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT IntSet := ADTSet(INTEGER, Int.Hash, Int.Equal) IN Std;
IMPORT StrSet := ADTSet(String.STRING, String.Hash, String.Equal) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTSet";

VAR
    dupCount, dispCount, dispSum : INTEGER;

PROCEDURE CountDup(VAR dst: INTEGER; src-: INTEGER);
BEGIN INC(dupCount); dst := src END CountDup;

PROCEDURE CountDisp(VAR dst: INTEGER);
BEGIN INC(dispCount); INC(dispSum, dst); dst := -1 END CountDisp;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestInitDefaultsAndDisposedGuards;
    VAR
        set : IntSet.Set;
        it : IntSet.Iterator;
        elements : IntSet.ElementVector;
        val : INTEGER;
    BEGIN
        (* Uninitialized set (storage = NIL) guards *)
        Assert(set.Size() = 0, __LINE__);
        Assert(~set.In(1), __LINE__);
        set.Excl(1);
        set.Clear();
        val := -99;
        Assert(~set.Pop(val) & (val = -99), __LINE__);
        elements := set.Elements(); Assert(elements.Size() = 0, __LINE__); elements.Dispose();
        set.First(it);
        Assert(~it.Next(val) & (val = -99), __LINE__);
        set.Dispose();

        (* Init with capacity < 2 (clamped to 2) and default callbacks *)
        set.Init(0);
        Assert(set.Size() = 0, __LINE__);
        Assert(set.duplicate = IntSet.DefaultDuplicateElement, __LINE__);
        Assert(set.dispose = IntSet.DefaultDisposeElement, __LINE__);
        elements := set.Elements(); Assert(elements.Size() = 0, __LINE__); elements.Dispose();
        set.Incl(10); set.Incl(20);
        Assert((set.Size() = 2) & set.In(10) & set.In(20), __LINE__);
        set.Dispose();

        (* Non-power-of-2 capacity (5 -> rounded up to 8) *)
        set.Init(5);
        set.Incl(42);
        Assert((set.Size() = 1) & set.In(42), __LINE__);
        set.Dispose();

        (* All guards hold after Dispose() *)
        Assert(set.Size() = 0, __LINE__);
        Assert(~set.In(42), __LINE__);
        set.Excl(42);
        set.Clear();
        val := -77;
        Assert(~set.Pop(val) & (val = -77), __LINE__);
        elements := set.Elements(); Assert(elements.Size() = 0, __LINE__); elements.Dispose();
        set.First(it);
        Assert(~it.Next(val) & (val = -77), __LINE__);
        set.Dispose();

        (* Default callbacks directly *)
        val := 0;
        IntSet.DefaultDuplicateElement(val, 33); Assert(val = 33, __LINE__);
        IntSet.DefaultDisposeElement(val); Assert(val = 33, __LINE__);
    END TestInitDefaultsAndDisposedGuards;

    PROCEDURE TestIntSetCore;
    VAR
        set : IntSet.Set;
        it : IntSet.Iterator;
        elements : IntSet.ElementVector;
        i, j, count : INTEGER;
    BEGIN
        set.Init(2);

        (* Empty iterator and Excl on empty set *)
        set.First(it);
        Assert(~it.Next(i), __LINE__);
        set.Excl(1);
        Assert(set.Size() = 0, __LINE__);

        set.Incl(1);
        set.Incl(-1);
        set.Incl(100);
        set.Incl(100);
        set.Incl(9999);
        Assert(set.Size() = 4, __LINE__);

        Assert(~set.In(2), __LINE__);
        Assert(set.In(1), __LINE__);
        Assert(set.In(-1), __LINE__);
        Assert(set.In(100), __LINE__);
        Assert(set.In(9999), __LINE__);

        (* Excl missing is a no-op; Excl existing removes it *)
        set.Excl(2);
        Assert(set.Size() = 4, __LINE__);
        set.Excl(100);
        Assert(set.Size() = 3, __LINE__);
        Assert(set.In(1) & set.In(-1) & ~set.In(100) & set.In(9999), __LINE__);

        set.Incl(100);
        Assert(set.Size() = 4, __LINE__);

        (* Iterator Next and Reset *)
        set.First(it);
        count := 0;
        WHILE it.Next(i) DO
            Assert((i = 9999) OR (i = 100) OR (i = 1) OR (i = -1), __LINE__);
            INC(count);
        END;
        Assert(count = 4, __LINE__);
        Assert(~it.Next(i), __LINE__);

        it.Reset();
        count := 0;
        WHILE it.Next(i) DO
            Assert((i = 9999) OR (i = 100) OR (i = 1) OR (i = -1), __LINE__);
            INC(count);
        END;
        Assert(count = 4, __LINE__);

        elements := set.Elements();
        Assert(elements.Size() = 4, __LINE__);
        elements.Sort(Int.Compare);
        Assert(elements.Pop(i) & (i = 9999), __LINE__);
        Assert(elements.Pop(i) & (i = 100), __LINE__);
        Assert(elements.Pop(i) & (i = 1), __LINE__);
        Assert(elements.Pop(i) & (i = -1), __LINE__);
        Assert(~elements.Pop(i), __LINE__);
        elements.Dispose();

        FOR i := 0 TO INTEGER(set.Size()) - 1 DO
            Assert(set.Pop(j), __LINE__);
        END;
        Assert((set.Size() = 0) & ~set.Pop(j), __LINE__);
        set.Dispose();
    END TestIntSetCore;

    PROCEDURE TestCallbacks;
    VAR
        set : IntSet.Set;
        val : INTEGER;
    BEGIN
        dupCount := 0; dispCount := 0; dispSum := 0;

        set.Init(8);
        set.duplicate := CountDup;
        set.dispose := CountDisp;

        set.Incl(10); set.Incl(20); set.Incl(30); set.Incl(40);
        Assert((dupCount = 4) & (dispCount = 0), __LINE__);

        (* Duplicate Incl does not call duplicate or increase size *)
        set.Incl(20);
        Assert((set.Size() = 4) & (dupCount = 4) & (dispCount = 0), __LINE__);

        (* Excl missing does not call dispose *)
        set.Excl(99);
        Assert((set.Size() = 4) & (dispCount = 0), __LINE__);

        (* Excl existing calls dispose once with exact value *)
        set.Excl(30);
        Assert((set.Size() = 3) & (dispCount = 1) & (dispSum = 30), __LINE__);

        (* Pop transfers ownership without calling dispose *)
        Assert(set.Pop(val), __LINE__);
        Assert((set.Size() = 2) & (dispCount = 1), __LINE__);

        (* Clear disposes remaining 2 active elements; second Clear disposes 0 *)
        set.Clear();
        Assert((set.Size() = 0) & (dispCount = 3) & (dispSum = 100 - val), __LINE__);
        set.Clear();
        Assert(dispCount = 3, __LINE__);

        (* Dispose cleans up remaining active elements; second Dispose disposes 0 *)
        set.Incl(5); set.Incl(7);
        set.Dispose();
        Assert((dispCount = 5) & (dispSum = 112 - val), __LINE__);
        set.Dispose();
        Assert(dispCount = 5, __LINE__);
    END TestCallbacks;

    PROCEDURE TestStringSetOwnership;
    VAR
        set : StrSet.Set;
        it : StrSet.Iterator;
        elems : StrSet.ElementVector;
        tmp, s, popped : String.STRING;
        count : INTEGER;
    BEGIN
        tmp := NIL; s := NIL; popped := NIL;
        set.Init(4);
        set.duplicate := String.Duplicate;
        set.dispose := String.Dispose;

        (* Reused temp string proves deep duplication *)
        set.Incl(String.S(tmp, "delta"));
        set.Incl(String.S(tmp, "alpha"));
        set.Incl(String.S(tmp, "charlie"));
        set.Incl(String.S(tmp, "alpha"));
        set.Incl(String.S(tmp, "bravo"));
        String.Assign(tmp, "mutated");

        Assert(set.Size() = 4, __LINE__);
        Assert(set.In(String.S(tmp, "alpha")), __LINE__);
        Assert(set.In(String.S(tmp, "bravo")), __LINE__);
        Assert(set.In(String.S(tmp, "charlie")), __LINE__);
        Assert(set.In(String.S(tmp, "delta")), __LINE__);
        Assert(~set.In(String.S(tmp, "mutated")), __LINE__);

        set.Excl(String.S(tmp, "charlie"));
        Assert((set.Size() = 3) & ~set.In(String.S(tmp, "charlie")), __LINE__);

        elems := set.Elements();
        Assert(elems.Size() = 3, __LINE__);
        elems.Sort(String.Compare);
        s := elems.At(0); Assert(s^ = "alpha", __LINE__);
        s := elems.At(1); Assert(s^ = "bravo", __LINE__);
        s := elems.At(2); Assert(s^ = "delta", __LINE__);
        elems.Dispose();

        set.First(it);
        count := 0;
        WHILE it.Next(s) DO INC(count) END;
        Assert(count = 3, __LINE__);

        (* Pop transfers ownership; popped string remains valid after Dispose *)
        Assert(set.Pop(popped) & (popped # NIL), __LINE__);
        Assert(set.Size() = 2, __LINE__);
        set.Dispose();
        Assert((popped^ = "alpha") OR (popped^ = "bravo") OR (popped^ = "delta"), __LINE__);

        String.Dispose(popped);
        String.Dispose(tmp);
    END TestStringSetOwnership;

    PROCEDURE TestCollisionsAndWrapAround;
    VAR
        collisions : IntSet.Set;
        col7 : ARRAY 4 OF INTEGER;
        col6 : ARRAY 2 OF INTEGER;
        i, j, n : INTEGER;
    BEGIN
        (* Find 4 elements colliding in bucket 7 and 2 in bucket 6 (capacity 8) *)
        i := 0; j := 0; n := 0;
        WHILE (i < 4) OR (j < 2) DO
            IF (i < 4) & (LENGTH(SYSTEM.SET(Int.Hash(n)) * SYSTEM.SET(7)) = 7) THEN
                col7[i] := n; INC(i);
            ELSIF (j < 2) & (LENGTH(SYSTEM.SET(Int.Hash(n)) * SYSTEM.SET(7)) = 6) THEN
                col6[j] := n; INC(j);
            END;
            INC(n);
        END;

        collisions.Init(8);
        collisions.Incl(col7[0]);
        collisions.Incl(col7[1]);
        collisions.Incl(col7[2]);
        collisions.Incl(col7[3]);
        Assert(collisions.Size() = 4, __LINE__);
        collisions.Excl(col7[1]);
        Assert(~collisions.In(col7[1]), __LINE__);
        Assert(collisions.In(col7[0]) & collisions.In(col7[2]) & collisions.In(col7[3]), __LINE__);
        Assert(collisions.Size() = 3, __LINE__);

        Assert(collisions.Pop(j), __LINE__);
        Assert(~collisions.In(j) & (collisions.Size() = 2), __LINE__);
        IF j # col7[0] THEN Assert(collisions.In(col7[0]), __LINE__) END;
        IF j # col7[2] THEN Assert(collisions.In(col7[2]), __LINE__) END;
        IF j # col7[3] THEN Assert(collisions.In(col7[3]), __LINE__) END;

        (* Clear, re-insert mixed home buckets (6 & 7) in wrap-around cluster, delete head *)
        collisions.Clear();
        Assert((collisions.Size() = 0) & ~collisions.Pop(j), __LINE__);
        collisions.Incl(col6[0]);
        collisions.Incl(col7[0]);
        collisions.Incl(col6[1]);
        collisions.Incl(col7[1]);
        collisions.Excl(col6[0]);
        Assert(~collisions.In(col6[0]), __LINE__);
        Assert(collisions.In(col7[0]) & collisions.In(col6[1]) & collisions.In(col7[1]), __LINE__);
        Assert(~collisions.In(col7[2]), __LINE__);
        collisions.Dispose();
        Assert((collisions.Size() = 0) & ~collisions.In(col7[0]), __LINE__);
    END TestCollisionsAndWrapAround;

    PROCEDURE TestGrowthShrinkStress;
    CONST N = 60;
    VAR
        set : IntSet.Set;
        it : IntSet.Iterator;
        elems : IntSet.ElementVector;
        i, val, count : INTEGER;
    BEGIN
        set.Init(2);
        FOR i := 0 TO N - 1 DO
            set.Incl(i);
            Assert(set.Size() = i + 1, __LINE__);
        END;
        (* Re-inserting duplicates keeps size at N *)
        FOR i := 0 TO N - 1 DO set.Incl(i) END;
        Assert(set.Size() = N, __LINE__);

        FOR i := 0 TO N - 1 DO Assert(set.In(i), __LINE__) END;

        elems := set.Elements();
        Assert(elems.Size() = N, __LINE__);
        elems.Sort(Int.Compare);
        FOR i := 0 TO N - 1 DO Assert(elems.At(i) = i, __LINE__) END;
        elems.Dispose();

        set.First(it);
        count := 0;
        WHILE it.Next(val) DO
            Assert((val >= 0) & (val < N), __LINE__);
            INC(count);
        END;
        Assert(count = N, __LINE__);

        (* Exclude 55 elements -> triggers multiple automatic shrinks (size <= capacity DIV 10) *)
        FOR i := 0 TO 54 DO
            set.Excl(i);
            Assert(~set.In(i), __LINE__);
        END;
        Assert(set.Size() = 5, __LINE__);
        FOR i := 55 TO N - 1 DO Assert(set.In(i), __LINE__) END;

        (* Re-insert and drain completely via Pop *)
        FOR i := 0 TO 54 DO set.Incl(i) END;
        Assert(set.Size() = N, __LINE__);
        count := 0;
        WHILE set.Pop(val) DO
            Assert((val >= 0) & (val < N), __LINE__);
            INC(count);
        END;
        Assert((count = N) & (set.Size() = 0), __LINE__);

        set.Dispose();
    END TestGrowthShrinkStress;

BEGIN
    Testing.Begin(test, M);

    TestInitDefaultsAndDisposedGuards();
    TestIntSetCore();
    TestCallbacks();
    TestStringSetOwnership();
    TestCollisionsAndWrapAround();
    TestGrowthShrinkStress();

    Testing.End(test);
END Run;

END TestADTSet.
