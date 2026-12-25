MODULE TestADTDictionary;
IMPORT SYSTEM;
IN Std IMPORT Testing := O2Testing, String;
IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT IntDict := ADTDictionary(INTEGER, INTEGER, Int.Hash, Int.Equal) IN Std;
IMPORT ADTDictionary(String.STRING, INTEGER, String.Hash, String.Equal) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTDictionary";


PROCEDURE Run* (VAR test: TEST);
VAR
    s, key : String.STRING;
    dict : ADTDictionary.Dictionary;
    collisions : IntDict.Dictionary;
    it : ADTDictionary.Iterator;
    values : ADTDictionary.ValueVector;
    keys : ADTDictionary.KeyVector;
    col : ARRAY 4 OF INTEGER;
    i, n, value : INTEGER;
    ret : BOOLEAN;

    PROCEDURE Assert(b: BOOLEAN; id: LONGINT) ;
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert ;
BEGIN
    Testing.Begin(test, M);

    dict.Init(2);
    (* dictionary handles copy of keys *)
    dict.duplicateKey := String.Duplicate;
    dict.disposeKey := String.Dispose;

    (* Empty Keys/Values must not abort *)
    keys := dict.Keys();
    Assert(keys.Size() = 0, __LINE__);
    keys.Dispose();
    values := dict.Values();
    Assert(values.Size() = 0, __LINE__);
    values.Dispose();

    dict.Set(String.S(key, "test"), 1);
    dict.Set(String.S(key, "a"), 4);
    dict.Set(String.S(key, "c"), -1);

    value := 0;
    ret := dict.Get(String.S(key, "test"), value);
    Assert(ret & (value = 1), __LINE__);

    ret := dict.Get(String.S(key, "a"), value);
    Assert(ret & (value = 4), __LINE__);

    ret := dict.Get(String.S(key, "c"), value);
    Assert(ret & (value = -1), __LINE__);

    ret := dict.Get(String.S(key, "b"), value);
    Assert(~ret, __LINE__);

    dict.Discard(String.S(key, "a"));

    ret := dict.Get(String.S(key, "test"), value);
    Assert(ret & (value = 1), __LINE__);

    ret := dict.Get(String.S(key, "a"), value);
    Assert(~ret, __LINE__);

    ret := dict.Get(String.S(key, "c"), value);
    Assert(ret & (value = -1), __LINE__);

    ret := dict.Get(String.S(key, "b"), value);
    Assert(~ret, __LINE__);

    dict.Clear();
    Assert(~dict.PopItem(s, value), __LINE__);
    String.Dispose(s);

    dict.Set(String.S(key, "test"), 1);
    dict.Set(String.S(key, "a"), 4);
    dict.Set(String.S(key, "c"), -1);

    value := 0;
    ret := dict.Get(String.S(key, "test"), value);
    Assert(ret & (value = 1), __LINE__);

    ret := dict.Get(String.S(key, "a"), value);
    Assert(ret & (value = 4), __LINE__);

    ret := dict.Get(String.S(key, "c"), value);
    Assert(ret & (value = -1), __LINE__);

    ret := dict.Get(String.S(key, "b"), value);
    Assert(~ret, __LINE__);

    dict.First(it);
    WHILE it.NextItem(s, value) DO
        Assert((value = 1) OR (value = 4) OR (value = -1), __LINE__);
    END;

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

    (* Find 4 keys colliding in bucket 7 (wrap-around cluster) for capacity 8 *)
    i := 0; n := 0;
    WHILE i < 4 DO
        IF LENGTH(SYSTEM.SET(Int.Hash(n)) * SYSTEM.SET(7)) = 7 THEN
            col[i] := n;
            INC(i);
        END;
        INC(n);
    END;

    collisions.Init(8);
    collisions.Set(col[0], 100);
    collisions.Set(col[1], 200);
    collisions.Set(col[2], 300);
    collisions.Set(col[3], 400);
    Assert(collisions.Size() = 4, __LINE__);
    Assert(collisions.Remove(col[1]), __LINE__);
    Assert(~collisions.HasKey(col[1]), __LINE__);
    Assert(collisions.Get(col[0], value) & (value = 100), __LINE__);
    Assert(collisions.Get(col[2], value) & (value = 300), __LINE__);
    Assert(collisions.Get(col[3], value) & (value = 400), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);
    Assert(collisions.Pop(i), __LINE__);
    Assert(~collisions.HasKey(i), __LINE__);
    Assert(collisions.Size() = 2, __LINE__);
    IF i # col[0] THEN Assert(collisions.Get(col[0], value) & (value = 100), __LINE__) END;
    IF i # col[2] THEN Assert(collisions.Get(col[2], value) & (value = 300), __LINE__) END;
    IF i # col[3] THEN Assert(collisions.Get(col[3], value) & (value = 400), __LINE__) END;
    collisions.Clear();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.PopItem(i, value), __LINE__);
    (* Re-insert after Clear and probe missing key *)
    collisions.Set(col[0], 500);
    collisions.Set(col[2], 600);
    Assert(collisions.Get(col[0], value) & (value = 500), __LINE__);
    Assert(collisions.Get(col[2], value) & (value = 600), __LINE__);
    Assert(~collisions.HasKey(col[3]), __LINE__);
    collisions.Dispose();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.HasKey(col[0]), __LINE__);

    Testing.End(test);
END Run;

END TestADTDictionary.
