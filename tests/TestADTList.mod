MODULE TestADTList;
IN Std IMPORT Testing := O2Testing, String;
IMPORT IntPair := ADTPair(INTEGER, INTEGER) IN Std;
IMPORT StrList := ADTList(String.STRING) IN Std;
IMPORT IntList := ADTList(INTEGER) IN Std;
IMPORT PairList := ADTList(IntPair.Pair) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTList";

VAR
    dupCount, dispCount, dispSum, applyCount : INTEGER;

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

PROCEDURE DoubleElement(VAR elem: INTEGER);
BEGIN
    INC(applyCount);
    elem := elem * 2
END DoubleElement;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestInitEmptyAndDefaults;
    VAR
        list : IntList.List;
        it : IntList.Iterator;
        val : INTEGER;
    BEGIN
        list.Init();
        Assert(list.IsEmpty(), __LINE__);
        Assert(list.Size() = 0, __LINE__);
        Assert(list.duplicate = IntList.DefaultDuplicateElement, __LINE__);
        Assert(list.dispose = IntList.DefaultDisposeElement, __LINE__);

        (* Pop, PopHead, and Iterators on empty list leave output untouched *)
        val := -99;
        Assert(~list.Pop(val) & (val = -99), __LINE__);
        Assert(~list.PopHead(val) & (val = -99), __LINE__);
        list.First(it);
        Assert(~it.Next(val) & (val = -99), __LINE__);
        list.Last(it);
        Assert(~it.Next(val) & (val = -99), __LINE__);

        (* Apply and Dispose on empty list *)
        applyCount := 0;
        list.Apply(DoubleElement);
        Assert(applyCount = 0, __LINE__);
        list.Dispose();
        Assert(list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* Default callbacks directly *)
        val := 0;
        IntList.DefaultDuplicateElement(val, 55);
        Assert(val = 55, __LINE__);
        IntList.DefaultDisposeElement(val);
        Assert(val = 55, __LINE__);
    END TestInitEmptyAndDefaults;

    PROCEDURE TestAppendHeadAndSingleElement;
    VAR
        list : IntList.List;
        it : IntList.Iterator;
        val : INTEGER;
    BEGIN
        list.Init();

        (* AppendHead on empty list (size = 0 branch) *)
        list.AppendHead(10);
        Assert(~list.IsEmpty() & (list.Size() = 1), __LINE__);
        list.First(it);
        Assert(it.Next(val) & (val = 10), __LINE__);
        Assert(~it.Next(val), __LINE__);
        list.Last(it);
        Assert(it.Next(val) & (val = 10), __LINE__);
        Assert(~it.Next(val), __LINE__);

        (* Pop single element inserted via AppendHead *)
        Assert(list.Pop(val) & (val = 10), __LINE__);
        Assert(list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* Append on empty list + PopHead single element *)
        list.Append(20);
        Assert(~list.IsEmpty() & (list.Size() = 1), __LINE__);
        Assert(list.PopHead(val) & (val = 20), __LINE__);
        Assert(list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* Build multi-element list purely with AppendHead *)
        list.AppendHead(3);
        list.AppendHead(2);
        list.AppendHead(1);
        Assert(list.Size() = 3, __LINE__);

        list.First(it);
        Assert(it.Next(val) & (val = 1), __LINE__);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(it.Next(val) & (val = 3), __LINE__);
        Assert(~it.Next(val), __LINE__);

        list.Last(it);
        Assert(it.Next(val) & (val = 3), __LINE__);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(it.Next(val) & (val = 1), __LINE__);
        Assert(~it.Next(val), __LINE__);

        (* Pop from tail and verify both forward and reverse iterators remain consistent *)
        Assert(list.Pop(val) & (val = 3), __LINE__);
        Assert(list.Size() = 2, __LINE__);
        list.First(it);
        Assert(it.Next(val) & (val = 1), __LINE__);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(~it.Next(val), __LINE__);
        list.Last(it);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(it.Next(val) & (val = 1), __LINE__);
        Assert(~it.Next(val), __LINE__);

        (* PopHead and verify both forward and reverse iterators stop cleanly at new head *)
        list.Append(3);
        Assert(list.PopHead(val) & (val = 1), __LINE__);
        Assert(list.Size() = 2, __LINE__);
        list.First(it);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(it.Next(val) & (val = 3), __LINE__);
        Assert(~it.Next(val), __LINE__);
        list.Last(it);
        Assert(it.Next(val) & (val = 3), __LINE__);
        Assert(it.Next(val) & (val = 2), __LINE__);
        Assert(~it.Next(val), __LINE__);

        list.Dispose();
    END TestAppendHeadAndSingleElement;

    PROCEDURE TestApplyAndCallbacks;
    VAR
        list : IntList.List;
        it : IntList.Iterator;
        val : INTEGER;
    BEGIN
        dupCount := 0; dispCount := 0; dispSum := 0; applyCount := 0;

        list.Init();
        list.duplicate := CountDuplicate;
        list.dispose := CountDispose;

        list.Append(10);
        list.Append(20);
        list.AppendHead(5);
        list.Append(30);
        Assert((list.Size() = 4) & (dupCount = 4) & (dispCount = 0), __LINE__);

        (* Apply mutates all elements in place: [5, 10, 20, 30] -> [10, 20, 40, 60] *)
        list.Apply(DoubleElement);
        Assert(applyCount = 4, __LINE__);
        list.First(it);
        Assert(it.Next(val) & (val = 10), __LINE__);
        Assert(it.Next(val) & (val = 20), __LINE__);
        Assert(it.Next(val) & (val = 40), __LINE__);
        Assert(it.Next(val) & (val = 60), __LINE__);
        Assert(~it.Next(val), __LINE__);

        (* Pop and PopHead transfer ownership without invoking dispose *)
        Assert(list.Pop(val) & (val = 60), __LINE__);
        Assert(list.PopHead(val) & (val = 10), __LINE__);
        Assert((list.Size() = 2) & (dispCount = 0), __LINE__);

        (* Dispose invokes dispose on remaining elements [20, 40] *)
        list.Dispose();
        Assert(list.IsEmpty() & (list.Size() = 0), __LINE__);
        Assert((dispCount = 2) & (dispSum = 60), __LINE__);

        (* Second Dispose does not invoke dispose again *)
        list.Dispose();
        Assert((dispCount = 2) & (dispSum = 60), __LINE__);

        (* List is reusable after Dispose *)
        list.Append(7);
        Assert((list.Size() = 1) & (dupCount = 5), __LINE__);
        list.Dispose();
        Assert((dispCount = 3) & (dispSum = 67), __LINE__);
    END TestApplyAndCallbacks;

    PROCEDURE TestStringListAndOwnership;
    VAR
        s, tmp, poppedTail, poppedHead : String.STRING;
        list : StrList.List;
        itFwd, itRev : StrList.Iterator;
    BEGIN
        s := NIL; tmp := NIL; poppedTail := NIL; poppedHead := NIL;

        (* Reference-mode String list (default callbacks + manual Apply(String.Dispose)) *)
        list.Init();
        Assert(list.IsEmpty(), __LINE__);
        list.Append(String.New("123"));
        list.Append(String.New("456"));
        list.Append(String.New("789"));
        list.AppendHead(String.New("abc"));
        Assert(~list.IsEmpty() & (list.Size() = 4), __LINE__);

        (* Pop LIFO *)
        Assert(list.Pop(s) & (s^ = "789"), __LINE__); String.Dispose(s);
        Assert(list.Pop(s) & (s^ = "456"), __LINE__); String.Dispose(s);
        Assert(list.Pop(s) & (s^ = "123"), __LINE__); String.Dispose(s);
        Assert(list.Pop(s) & (s^ = "abc"), __LINE__); String.Dispose(s);
        Assert(~list.Pop(s) & list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* PopHead FIFO *)
        list.Append(String.New("123"));
        list.Append(String.New("456"));
        list.Append(String.New("789"));
        list.AppendHead(String.New("abc"));
        Assert(~list.IsEmpty() & (list.Size() = 4), __LINE__);
        Assert(list.PopHead(s) & (s^ = "abc"), __LINE__); String.Dispose(s);
        Assert(list.PopHead(s) & (s^ = "123"), __LINE__); String.Dispose(s);
        Assert(list.PopHead(s) & (s^ = "456"), __LINE__); String.Dispose(s);
        Assert(list.PopHead(s) & (s^ = "789"), __LINE__); String.Dispose(s);
        Assert(~list.PopHead(s) & list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* Simultaneous forward and reverse iterators *)
        list.Append(String.New("123"));
        list.Append(String.New("456"));
        list.Append(String.New("789"));
        list.AppendHead(String.New("abc"));
        list.First(itFwd);
        list.Last(itRev);
        Assert(itFwd.Next(s) & (s^ = "abc"), __LINE__);
        Assert(itRev.Next(s) & (s^ = "789"), __LINE__);
        Assert(itFwd.Next(s) & (s^ = "123"), __LINE__);
        Assert(itRev.Next(s) & (s^ = "456"), __LINE__);
        Assert(itFwd.Next(s) & (s^ = "456"), __LINE__);
        Assert(itRev.Next(s) & (s^ = "123"), __LINE__);
        Assert(itFwd.Next(s) & (s^ = "789"), __LINE__);
        Assert(itRev.Next(s) & (s^ = "abc"), __LINE__);
        Assert(~itFwd.Next(s), __LINE__);
        Assert(~itRev.Next(s), __LINE__);
        (* Repeated Next after end remains FALSE *)
        Assert(~itFwd.Next(s), __LINE__);
        Assert(~itRev.Next(s), __LINE__);

        list.Apply(String.Dispose);
        list.Dispose();
        Assert(list.IsEmpty() & (list.Size() = 0), __LINE__);

        (* Owned-mode String list with String.Duplicate / String.Dispose *)
        list.Init();
        list.duplicate := String.Duplicate;
        list.dispose := String.Dispose;
        list.Append(String.S(tmp, "beta"));
        list.Append(String.S(tmp, "gamma"));
        list.AppendHead(String.S(tmp, "alpha"));
        list.Append(String.S(tmp, "delta"));
        String.Assign(tmp, "mutated");

        Assert(list.Pop(poppedTail) & (poppedTail^ = "delta"), __LINE__);
        Assert(list.PopHead(poppedHead) & (poppedHead^ = "alpha"), __LINE__);
        Assert(list.Size() = 2, __LINE__);

        (* Dispose frees remaining ("beta", "gamma"); popped strings stay valid *)
        list.Dispose();
        Assert(poppedTail^ = "delta", __LINE__);
        Assert(poppedHead^ = "alpha", __LINE__);

        String.Dispose(poppedTail);
        String.Dispose(poppedHead);
        String.Dispose(tmp);
    END TestStringListAndOwnership;

    PROCEDURE TestDequeAndPairList;
    VAR
        list : IntList.List;
        plist : PairList.List;
        pit : PairList.Iterator;
        p, out : IntPair.Pair;
        i, val : INTEGER;
    BEGIN
        (* FIFO queue stress: 30 elements *)
        list.Init();
        FOR i := 0 TO 29 DO
            list.Append(i);
            Assert(list.Size() = i + 1, __LINE__);
        END;
        FOR i := 0 TO 29 DO
            Assert(list.PopHead(val) & (val = i), __LINE__);
            Assert(list.Size() = 29 - i, __LINE__);
        END;
        Assert(list.IsEmpty(), __LINE__);

        (* LIFO stack stress: 30 elements via AppendHead + PopHead *)
        FOR i := 0 TO 29 DO list.AppendHead(i) END;
        FOR i := 29 TO 0 BY -1 DO
            Assert(list.PopHead(val) & (val = i), __LINE__);
        END;
        Assert(list.IsEmpty(), __LINE__);
        list.Dispose();

        (* Record element type (ADTPair) *)
        plist.Init();
        p.first := 1; p.second := 10; plist.Append(p);
        p.first := 2; p.second := 20; plist.Append(p);
        p.first := 0; p.second := 5;  plist.AppendHead(p);
        Assert(plist.Size() = 3, __LINE__);

        plist.First(pit);
        Assert(pit.Next(out) & (out.first = 0) & (out.second = 5), __LINE__);
        Assert(pit.Next(out) & (out.first = 1) & (out.second = 10), __LINE__);
        Assert(pit.Next(out) & (out.first = 2) & (out.second = 20), __LINE__);
        Assert(~pit.Next(out), __LINE__);

        Assert(plist.Pop(out) & (out.first = 2) & (out.second = 20), __LINE__);
        Assert(plist.PopHead(out) & (out.first = 0) & (out.second = 5), __LINE__);
        Assert(plist.Pop(out) & (out.first = 1) & (out.second = 10), __LINE__);
        Assert(plist.IsEmpty(), __LINE__);
        plist.Dispose();
    END TestDequeAndPairList;

BEGIN
    Testing.Begin(test, M);

    TestInitEmptyAndDefaults();
    TestAppendHeadAndSingleElement();
    TestApplyAndCallbacks();
    TestStringListAndOwnership();
    TestDequeAndPairList();

    Testing.End(test);
END Run;

END TestADTList.
