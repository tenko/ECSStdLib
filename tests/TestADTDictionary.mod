MODULE TestADTDictionary;
IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, String;
IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT IntDict := ADTDictionary(INTEGER, INTEGER, Int.Hash, Int.Equal) IN Std;
IMPORT StrIntDict := ADTDictionary(String.STRING, INTEGER, String.Hash, String.Equal) IN Std;
IMPORT StrStrDict := ADTDictionary(String.STRING, String.STRING, String.Hash, String.Equal) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTDictionary";

VAR
    dupKeyCount, dispKeyCount, dispKeySum : INTEGER;
    dupValCount, dispValCount, dispValSum : INTEGER;

PROCEDURE CountDupKey(VAR dst: INTEGER; src-: INTEGER);
BEGIN INC(dupKeyCount); dst := src END CountDupKey;

PROCEDURE CountDispKey(VAR dst: INTEGER);
BEGIN INC(dispKeyCount); INC(dispKeySum, dst); dst := -1 END CountDispKey;

PROCEDURE CountDupVal(VAR dst: INTEGER; src-: INTEGER);
BEGIN INC(dupValCount); dst := src END CountDupVal;

PROCEDURE CountDispVal(VAR dst: INTEGER);
BEGIN INC(dispValCount); INC(dispValSum, dst); dst := -1 END CountDispVal;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestInitDefaultsAndDisposedGuards;
    VAR
        dict : IntDict.Dictionary;
        it : IntDict.Iterator;
        keys : IntDict.KeyVector;
        vals : IntDict.ValueVector;
        k, v : INTEGER;
    BEGIN
        (* Uninitialized dictionary (storage = NIL) guards *)
        Assert(dict.Size() = 0, __LINE__);
        Assert(~dict.HasKey(1), __LINE__);
        v := -99;
        Assert(~dict.Get(1, v) & (v = -99), __LINE__);
        Assert(~dict.Remove(1), __LINE__);
        dict.Discard(1);
        dict.Clear();
        Assert(~dict.Pop(k), __LINE__);
        Assert(~dict.PopItem(k, v), __LINE__);
        keys := dict.Keys(); Assert(keys.Size() = 0, __LINE__); keys.Dispose();
        vals := dict.Values(); Assert(vals.Size() = 0, __LINE__); vals.Dispose();
        dict.First(it);
        Assert(~it.Next(k), __LINE__);
        Assert(~it.NextItem(k, v), __LINE__);
        dict.Dispose();

        (* Init with capacity < 2, non-power-of-2, and power-of-2; verify default callbacks *)
        dict.Init(0);
        Assert(dict.Size() = 0, __LINE__);
        Assert(dict.duplicateKey = IntDict.DefaultDuplicateKey, __LINE__);
        Assert(dict.disposeKey = IntDict.DefaultDisposeKey, __LINE__);
        Assert(dict.duplicateValue = IntDict.DefaultDuplicateValue, __LINE__);
        Assert(dict.disposeValue = IntDict.DefaultDisposeValue, __LINE__);
        dict.Set(1, 10);
        dict.Set(2, 20);
        Assert((dict.Size() = 2) & dict.Get(1, v) & (v = 10) & dict.Get(2, v) & (v = 20), __LINE__);
        dict.Dispose();

        (* Non-power-of-2 initial capacity (5 -> rounded to 8) *)
        dict.Init(5);
        dict.Set(10, 100);
        Assert((dict.Size() = 1) & dict.Get(10, v) & (v = 100), __LINE__);
        dict.Dispose();

        (* All guards hold after Dispose() as well *)
        Assert(dict.Size() = 0, __LINE__);
        Assert(~dict.HasKey(10), __LINE__);
        v := -77;
        Assert(~dict.Get(10, v) & (v = -77), __LINE__);
        Assert(~dict.Remove(10), __LINE__);
        dict.Discard(10);
        dict.Clear();
        Assert(~dict.Pop(k), __LINE__);
        Assert(~dict.PopItem(k, v), __LINE__);
        keys := dict.Keys(); Assert(keys.Size() = 0, __LINE__); keys.Dispose();
        vals := dict.Values(); Assert(vals.Size() = 0, __LINE__); vals.Dispose();
        dict.First(it);
        Assert(~it.Next(k), __LINE__);
        Assert(~it.NextItem(k, v), __LINE__);
        dict.Dispose();

        (* Default callbacks directly *)
        k := 0; v := 0;
        IntDict.DefaultDuplicateKey(k, 11); Assert(k = 11, __LINE__);
        IntDict.DefaultDisposeKey(k); Assert(k = 11, __LINE__);
        IntDict.DefaultDuplicateValue(v, 22); Assert(v = 22, __LINE__);
        IntDict.DefaultDisposeValue(v); Assert(v = 22, __LINE__);
    END TestInitDefaultsAndDisposedGuards;

    PROCEDURE TestStringIntDict;
    VAR
        s, key : String.STRING;
        dict : StrIntDict.Dictionary;
        it : StrIntDict.Iterator;
        values : StrIntDict.ValueVector;
        keys : StrIntDict.KeyVector;
        i, value, count : INTEGER;
        ret : BOOLEAN;
    BEGIN
        s := NIL; key := NIL;
        dict.Init(2);
        dict.duplicateKey := String.Duplicate;
        dict.disposeKey := String.Dispose;

        (* Empty Keys/Values must not abort *)
        keys := dict.Keys(); Assert(keys.Size() = 0, __LINE__); keys.Dispose();
        values := dict.Values(); Assert(values.Size() = 0, __LINE__); values.Dispose();

        dict.Set(String.S(key, "test"), 1);
        dict.Set(String.S(key, "a"), 4);
        dict.Set(String.S(key, "c"), -1);
        Assert(dict.Size() = 3, __LINE__);

        (* Update existing key changes value without increasing size *)
        dict.Set(String.S(key, "a"), 40);
        Assert(dict.Size() = 3, __LINE__);
        ret := dict.Get(String.S(key, "a"), value);
        Assert(ret & (value = 40), __LINE__);
        dict.Set(String.S(key, "a"), 4);

        ret := dict.Get(String.S(key, "test"), value); Assert(ret & (value = 1), __LINE__);
        ret := dict.Get(String.S(key, "a"), value);    Assert(ret & (value = 4), __LINE__);
        ret := dict.Get(String.S(key, "c"), value);    Assert(ret & (value = -1), __LINE__);
        ret := dict.Get(String.S(key, "b"), value);    Assert(~ret, __LINE__);

        (* Non-empty Keys() and Values() *)
        keys := dict.Keys();
        Assert(keys.Size() = 3, __LINE__);
        keys.Sort(String.Compare);
        s := keys.At(0); Assert(s^ = "a", __LINE__);
        s := keys.At(1); Assert(s^ = "c", __LINE__);
        s := keys.At(2); Assert(s^ = "test", __LINE__);
        keys.Dispose();

        values := dict.Values();
        Assert(values.Size() = 3, __LINE__);
        values.Sort(Int.Compare);
        Assert((values.At(0) = -1) & (values.At(1) = 1) & (values.At(2) = 4), __LINE__);
        values.Dispose();

        (* Discard existing and missing keys *)
        dict.Discard(String.S(key, "missing"));
        Assert(dict.Size() = 3, __LINE__);
        dict.Discard(String.S(key, "a"));
        Assert(dict.Size() = 2, __LINE__);
        Assert(~dict.Remove(String.S(key, "a")), __LINE__);

        ret := dict.Get(String.S(key, "test"), value); Assert(ret & (value = 1), __LINE__);
        ret := dict.Get(String.S(key, "a"), value);    Assert(~ret, __LINE__);
        ret := dict.Get(String.S(key, "c"), value);    Assert(ret & (value = -1), __LINE__);
        ret := dict.Get(String.S(key, "b"), value);    Assert(~ret, __LINE__);

        dict.Clear();
        Assert(dict.Size() = 0, __LINE__);
        Assert(~dict.PopItem(s, value), __LINE__);
        s := NIL;

        dict.Set(String.S(key, "test"), 1);
        dict.Set(String.S(key, "a"), 4);
        dict.Set(String.S(key, "c"), -1);

        (* Iterator Next, NextItem, and Reset *)
        dict.First(it);
        count := 0;
        WHILE it.Next(s) DO
            Assert((s^ = "test") OR (s^ = "a") OR (s^ = "c"), __LINE__);
            INC(count);
        END;
        Assert(count = 3, __LINE__);
        Assert(~it.Next(s), __LINE__);

        it.Reset();
        count := 0;
        WHILE it.NextItem(s, value) DO
            Assert(((s^ = "test") & (value = 1)) OR ((s^ = "a") & (value = 4)) OR ((s^ = "c") & (value = -1)), __LINE__);
            INC(count);
        END;
        Assert(count = 3, __LINE__);
        Assert(~it.NextItem(s, value), __LINE__);

        String.Dispose(key);
        (* PopItem transfers key ownership without disposing it *)
        Assert(dict.PopItem(s, value), __LINE__);
        Assert((s # NIL) & (((s^ = "test") & (value = 1)) OR ((s^ = "a") & (value = 4)) OR ((s^ = "c") & (value = -1))), __LINE__);
        FOR i := 0 TO INTEGER(dict.Size()) - 1 DO
            Assert(dict.Pop(key), __LINE__);
            Assert(key # NIL, __LINE__);
            String.Dispose(key);
        END;
        Assert(~dict.Pop(key), __LINE__);
        dict.Dispose();
        (* Popped key remains valid after dict.Dispose() *)
        Assert((s^ = "test") OR (s^ = "a") OR (s^ = "c"), __LINE__);
        String.Dispose(s);
    END TestStringIntDict;

    PROCEDURE TestStringStringOwnership;
    VAR
        dict : StrStrDict.Dictionary;
        k, v, popKey, popVal, tmpK, tmpV : String.STRING;
    BEGIN
        k := NIL; v := NIL; popKey := NIL; popVal := NIL; tmpK := NIL; tmpV := NIL;
        dict.Init(4);
        dict.duplicateKey := String.Duplicate;
        dict.disposeKey := String.Dispose;
        dict.duplicateValue := String.Duplicate;
        dict.disposeValue := String.Dispose;

        dict.Set(String.S(tmpK, "k1"), String.S(tmpV, "val1"));
        dict.Set(String.S(tmpK, "k2"), String.S(tmpV, "val2"));
        dict.Set(String.S(tmpK, "k3"), String.S(tmpV, "val3"));
        (* Update value with longer and shorter strings *)
        dict.Set(String.S(tmpK, "k2"), String.S(tmpV, "a-much-longer-value-2"));
        Assert(dict.Get(String.S(tmpK, "k2"), v) & (v^ = "a-much-longer-value-2"), __LINE__);
        dict.Set(String.S(tmpK, "k2"), String.S(tmpV, "v2"));
        Assert(dict.Get(String.S(tmpK, "k2"), v) & (v^ = "v2"), __LINE__);

        (* PopItem transfers ownership of BOTH key and value *)
        Assert(dict.PopItem(popKey, popVal), __LINE__);
        Assert((popKey # NIL) & (popVal # NIL), __LINE__);

        (* Pop transfers key and disposes value *)
        Assert(dict.Pop(k), __LINE__);
        Assert(k # NIL, __LINE__);
        String.Dispose(k);

        (* Dispose cleans up remaining entry; popped key & value stay valid *)
        dict.Dispose();
        Assert((popKey^ = "k1") OR (popKey^ = "k2") OR (popKey^ = "k3"), __LINE__);
        Assert((popVal^ = "val1") OR (popVal^ = "v2") OR (popVal^ = "val3"), __LINE__);

        String.Dispose(popKey);
        String.Dispose(popVal);
        String.Dispose(tmpK);
        String.Dispose(tmpV);
    END TestStringStringOwnership;

    PROCEDURE TestCallbacks;
    VAR
        dict : IntDict.Dictionary;
        k, v : INTEGER;
    BEGIN
        dupKeyCount := 0; dispKeyCount := 0; dispKeySum := 0;
        dupValCount := 0; dispValCount := 0; dispValSum := 0;

        dict.Init(8);
        dict.duplicateKey := CountDupKey;
        dict.disposeKey := CountDispKey;
        dict.duplicateValue := CountDupVal;
        dict.disposeValue := CountDispVal;

        (* Insert 4 items *)
        dict.Set(1, 10); dict.Set(2, 20); dict.Set(3, 30); dict.Set(4, 40);
        Assert((dupKeyCount = 4) & (dupValCount = 4), __LINE__);
        Assert((dispKeyCount = 0) & (dispValCount = 0), __LINE__);

        (* Updating existing key invokes duplicateValue only (not duplicateKey) *)
        dict.Set(2, 25);
        Assert((dupKeyCount = 4) & (dupValCount = 5), __LINE__);

        (* Remove missing invokes 0 dispose callbacks *)
        Assert(~dict.Remove(99), __LINE__);
        Assert((dispKeyCount = 0) & (dispValCount = 0), __LINE__);

        (* Remove existing invokes both disposeKey and disposeValue *)
        Assert(dict.Remove(3), __LINE__);
        Assert((dispKeyCount = 1) & (dispKeySum = 3), __LINE__);
        Assert((dispValCount = 1) & (dispValSum = 30), __LINE__);

        (* Pop transfers key (no disposeKey) and disposes value (disposeValue) *)
        Assert(dict.Pop(k), __LINE__);
        Assert((dispKeyCount = 1) & (dispValCount = 2), __LINE__);

        (* PopItem transfers both key and value (no dispose callbacks) *)
        Assert(dict.PopItem(k, v), __LINE__);
        Assert((dispKeyCount = 1) & (dispValCount = 2), __LINE__);

        (* Clear disposes the 1 remaining item; second Clear disposes 0 *)
        dict.Clear();
        Assert((dispKeyCount = 2) & (dispValCount = 3), __LINE__);
        dict.Clear();
        Assert((dispKeyCount = 2) & (dispValCount = 3), __LINE__);

        (* Dispose cleans up active items; second Dispose disposes 0 *)
        dict.Set(10, 100); dict.Set(20, 200);
        dict.Dispose();
        Assert((dispKeyCount = 4) & (dispValCount = 5), __LINE__);
        dict.Dispose();
        Assert((dispKeyCount = 4) & (dispValCount = 5), __LINE__);
    END TestCallbacks;

    PROCEDURE TestCollisionsAndWrapAround;
    VAR
        collisions : IntDict.Dictionary;
        col7 : ARRAY 4 OF INTEGER;
        col6 : ARRAY 2 OF INTEGER;
        i, j, n, value : INTEGER;
    BEGIN
        (* Find 4 keys colliding in bucket 7 and 2 keys colliding in bucket 6 (capacity 8) *)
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
        collisions.Set(col7[0], 100);
        collisions.Set(col7[1], 200);
        collisions.Set(col7[2], 300);
        collisions.Set(col7[3], 400);
        Assert(collisions.Size() = 4, __LINE__);
        Assert(collisions.Remove(col7[1]), __LINE__);
        Assert(~collisions.HasKey(col7[1]), __LINE__);
        Assert(collisions.Get(col7[0], value) & (value = 100), __LINE__);
        Assert(collisions.Get(col7[2], value) & (value = 300), __LINE__);
        Assert(collisions.Get(col7[3], value) & (value = 400), __LINE__);
        Assert(collisions.Size() = 3, __LINE__);
        Assert(collisions.Pop(i), __LINE__);
        Assert(~collisions.HasKey(i), __LINE__);
        Assert(collisions.Size() = 2, __LINE__);
        IF i # col7[0] THEN Assert(collisions.Get(col7[0], value) & (value = 100), __LINE__) END;
        IF i # col7[2] THEN Assert(collisions.Get(col7[2], value) & (value = 300), __LINE__) END;
        IF i # col7[3] THEN Assert(collisions.Get(col7[3], value) & (value = 400), __LINE__) END;

        (* Clear, re-insert mixed home buckets (6 & 7) in contiguous wrap-around run, delete head *)
        collisions.Clear();
        Assert(collisions.Size() = 0, __LINE__);
        Assert(~collisions.PopItem(i, value), __LINE__);
        collisions.Set(col6[0], 60);  (* bucket 6 *)
        collisions.Set(col7[0], 70);  (* bucket 7 *)
        collisions.Set(col6[1], 61);  (* bucket 0 - displaced from 6 *)
        collisions.Set(col7[1], 71);  (* bucket 1 - displaced from 7 *)
        Assert(collisions.Remove(col6[0]), __LINE__);
        Assert(~collisions.HasKey(col6[0]), __LINE__);
        Assert(collisions.Get(col7[0], value) & (value = 70), __LINE__);
        Assert(collisions.Get(col6[1], value) & (value = 61), __LINE__);
        Assert(collisions.Get(col7[1], value) & (value = 71), __LINE__);
        Assert(~collisions.HasKey(col7[2]), __LINE__);
        collisions.Dispose();
    END TestCollisionsAndWrapAround;

    PROCEDURE TestGrowthShrinkStress;
    CONST N = 60;
    VAR
        dict : IntDict.Dictionary;
        it : IntDict.Iterator;
        keys : IntDict.KeyVector;
        vals : IntDict.ValueVector;
        i, k, v, count : INTEGER;
    BEGIN
        (* Grow from capacity 2 across multiple doublings up to 60 items *)
        dict.Init(2);
        FOR i := 0 TO N - 1 DO
            dict.Set(i, i * 10);
            Assert(dict.Size() = i + 1, __LINE__);
        END;
        FOR i := 0 TO N - 1 DO
            Assert(dict.HasKey(i), __LINE__);
            Assert(dict.Get(i, v) & (v = i * 10), __LINE__);
        END;

        (* Update all 60 values *)
        FOR i := 0 TO N - 1 DO dict.Set(i, i * 100) END;
        Assert(dict.Size() = N, __LINE__);

        (* Keys and Values return all 60 items *)
        keys := dict.Keys();
        Assert(keys.Size() = N, __LINE__);
        keys.Sort(Int.Compare);
        FOR i := 0 TO N - 1 DO Assert(keys.At(i) = i, __LINE__) END;
        keys.Dispose();

        vals := dict.Values();
        Assert(vals.Size() = N, __LINE__);
        vals.Sort(Int.Compare);
        FOR i := 0 TO N - 1 DO Assert(vals.At(i) = i * 100, __LINE__) END;
        vals.Dispose();

        (* Iterator count + Reset *)
        dict.First(it);
        count := 0;
        WHILE it.NextItem(k, v) DO
            Assert(v = k * 100, __LINE__);
            INC(count);
        END;
        Assert(count = N, __LINE__);

        (* Remove 55 items -> triggers multiple automatic shrinks (size <= capacity DIV 10) *)
        FOR i := 0 TO 54 DO
            Assert(dict.Remove(i), __LINE__);
            Assert(~dict.HasKey(i), __LINE__);
        END;
        Assert(dict.Size() = 5, __LINE__);
        FOR i := 55 TO N - 1 DO
            Assert(dict.Get(i, v) & (v = i * 100), __LINE__);
        END;

        (* Re-insert and drain completely via PopItem *)
        FOR i := 0 TO 54 DO dict.Set(i, i * 100) END;
        Assert(dict.Size() = N, __LINE__);
        count := 0;
        WHILE dict.PopItem(k, v) DO
            Assert(v = k * 100, __LINE__);
            INC(count);
        END;
        Assert((count = N) & (dict.Size() = 0), __LINE__);

        dict.Dispose();
    END TestGrowthShrinkStress;

BEGIN
    Testing.Begin(test, M);

    TestInitDefaultsAndDisposedGuards();
    TestStringIntDict();
    TestStringStringOwnership();
    TestCallbacks();
    TestCollisionsAndWrapAround();
    TestGrowthShrinkStress();

    Testing.End(test);
END Run;

END TestADTDictionary.
