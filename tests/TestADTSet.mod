MODULE TestADTSet;
IMPORT SYSTEM;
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
    col : ARRAY 4 OF INTEGER;
    i, j, n : INTEGER;

    PROCEDURE Assert(b: BOOLEAN; id: LONGINT) ;
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert ;
BEGIN
    Testing.Begin(test, M);

    set.Init(2);

    (* Empty Elements() must not abort *)
    elements := set.Elements();
    Assert(elements.Size() = 0, __LINE__);
    elements.Dispose();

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

    (* Find 4 elements colliding in bucket 7 (wrap-around cluster) for capacity 8 *)
    i := 0; n := 0;
    WHILE i < 4 DO
        IF LENGTH(SYSTEM.SET(Int.Hash(n)) * SYSTEM.SET(7)) = 7 THEN
            col[i] := n;
            INC(i);
        END;
        INC(n);
    END;

    collisions.Init(8);
    collisions.Incl(col[0]);
    collisions.Incl(col[1]);
    collisions.Incl(col[2]);
    collisions.Incl(col[3]);
    Assert(collisions.Size() = 4, __LINE__);
    collisions.Excl(col[1]);
    Assert(~collisions.In(col[1]), __LINE__);
    Assert(collisions.In(col[0]), __LINE__);
    Assert(collisions.In(col[2]), __LINE__);
    Assert(collisions.In(col[3]), __LINE__);
    Assert(collisions.Size() = 3, __LINE__);

    Assert(collisions.Pop(j), __LINE__);
    Assert(~collisions.In(j), __LINE__);
    Assert(collisions.Size() = 2, __LINE__);
    IF j # col[0] THEN Assert(collisions.In(col[0]), __LINE__) END;
    IF j # col[2] THEN Assert(collisions.In(col[2]), __LINE__) END;
    IF j # col[3] THEN Assert(collisions.In(col[3]), __LINE__) END;
    collisions.Clear();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.Pop(j), __LINE__);
    collisions.Incl(col[0]);
    collisions.Incl(col[2]);
    Assert(collisions.In(col[0]), __LINE__);
    Assert(collisions.In(col[2]), __LINE__);
    Assert(~collisions.In(col[3]), __LINE__);
    collisions.Dispose();
    Assert(collisions.Size() = 0, __LINE__);
    Assert(~collisions.In(col[0]), __LINE__);

    Testing.End(test);
END Run;

END TestADTSet.
