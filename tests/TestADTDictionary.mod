MODULE TestADTDictionary;
IN Std IMPORT Testing := O2Testing, String;
IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT ConstHashDict := ADTDictionary(INTEGER, INTEGER, Int.Hash, Int.Equal) IN Std;
IMPORT ADTDictionary(String.STRING, INTEGER, String.Hash, String.Equal) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTDictionary";


PROCEDURE Run* (VAR test: TEST);
VAR
    s, key : String.STRING;
    dict : ADTDictionary.Dictionary;
    collisions : ConstHashDict.Dictionary;
    it : ADTDictionary.Iterator;
    values : ADTDictionary.ValueVector;
    keys : ADTDictionary.KeyVector;
    i, value : INTEGER;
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
    FOR i := 0 TO INTEGER(dict.Size()) - 1 DO
        IGNORE(dict.Pop(key));
        String.Dispose(key);
    END;
    Assert(~dict.Pop(key), __LINE__);
    dict.Dispose();

    collisions.Init(2);
    collisions.Set(1, 100);
    collisions.Set(65, 200);
    collisions.Set(129, 300);
    collisions.Set(193, 400);
    Assert(collisions.Size() = 4, __LINE__);
    Assert(collisions.Remove(65), __LINE__);
    Assert(~collisions.HasKey(65), __LINE__);
    Assert(collisions.Get(1, value) & (value = 100), __LINE__);
    Assert(collisions.Get(129, value) & (value = 300), __LINE__);
    Assert(collisions.Get(193, value) & (value = 400), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);
    collisions.Dispose();
    collisions.Init(8);
    collisions.Set(1, 100);
    collisions.Set(65, 200);
    collisions.Set(129, 300);
    collisions.Set(193, 400);
    Assert(collisions.Pop(i), __LINE__);
    Assert(~collisions.HasKey(i), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);
    collisions.Set(257, 500);
    collisions.Set(321, 600);
    Assert(collisions.Get(257, value) & (value = 500), __LINE__);
    Assert(collisions.Get(321, value) & (value = 600), __LINE__);
    collisions.Clear();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.PopItem(i, value), __LINE__);
    collisions.Dispose();

    Testing.End(test);
END Run;

END TestADTDictionary.
