MODULE TestADTSet;
IMPORT Testing := O2Testing IN Std;

IMPORT Int := ADTBasicType(INTEGER) IN Std;
IMPORT ADTSet(INTEGER, Int.Hash, Int.Equal) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTSet";

PROCEDURE Run* (VAR test: TEST);
VAR
    set : ADTSet.Set;
    collisions : ADTSet.Set;
    it : ADTSet.Iterator;
    elements : ADTSet.ElementVector;
    i, j : INTEGER;

    PROCEDURE Assert(b: BOOLEAN; id: LONGINT) ;
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert ;
BEGIN
    Testing.Begin(test, M);

    set.Init(2);

    set.Incl(1);
    set.Incl(-1);
    set.Incl(100);
    set.Incl(100);
    set.Incl(9999);

    Assert(~set.In(2), __LINE__);
    Assert(set.In(1), __LINE__);
    Assert(set.In(-1), __LINE__);
    Assert(set.In(100), __LINE__);
    Assert(set.In(9999), __LINE__);

    set.Excl(100);
    Assert(set.In(1), __LINE__);
    Assert(set.In(-1), __LINE__);
    Assert(~set.In(100), __LINE__);
    Assert(set.In(9999), __LINE__);

    set.Incl(100);

    set.First(it);
    WHILE it.Next(i) DO
        IF (i # 9999) & (i # 100) & (i # 1) & (i # -1) THEN
            Assert(FALSE, __LINE__);
        END;
    END;

    elements := set.Elements();
    elements.Sort(Int.Compare);
    Assert(elements.Pop(i), __LINE__);
    Assert(i = 9999, __LINE__);
    Assert(elements.Pop(i), __LINE__);
    Assert(i = 100, __LINE__);
    Assert(elements.Pop(i), __LINE__);
    Assert(i = 1, __LINE__);
    Assert(elements.Pop(i), __LINE__);
    Assert(i = -1, __LINE__);
    Assert(~elements.Pop(i), __LINE__);
    elements.Dispose();

    FOR i := 0 TO INTEGER(set.Size()) - 1 DO
        IGNORE(set.Pop(j))
    END;
    Assert(~set.Pop(j), __LINE__);
    set.Dispose();

    collisions.Init(8);
    collisions.Incl(1);
    collisions.Incl(65);
    collisions.Incl(129);
    collisions.Incl(193);
    Assert(collisions.Size() = 4, __LINE__);
    collisions.Excl(65);
    Assert(~collisions.In(65), __LINE__);
    Assert(collisions.In(1), __LINE__);
    Assert(collisions.In(129), __LINE__);
    Assert(collisions.In(193), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);

    collisions.Dispose();
    collisions.Init(8);
    collisions.Incl(1);
    collisions.Incl(65);
    collisions.Incl(129);
    collisions.Incl(193);
    Assert(collisions.Pop(j), __LINE__);
    Assert(~collisions.In(j), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);
    IF j # 1 THEN Assert(collisions.In(1), __LINE__) END;
    IF j # 65 THEN Assert(collisions.In(65), __LINE__) END;
    IF j # 129 THEN Assert(collisions.In(129), __LINE__) END;
    IF j # 193 THEN Assert(collisions.In(193), __LINE__) END;
    collisions.Incl(257);
    collisions.Incl(321);
    Assert(collisions.In(257), __LINE__);
    Assert(collisions.In(321), __LINE__);
    collisions.Clear();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.Pop(j), __LINE__);
    collisions.Dispose();

    Testing.End(test);
END Run;

END TestADTSet.
