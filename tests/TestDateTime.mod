MODULE TestDateTime;
IN Std IMPORT Testing := O2Testing, Type, Char, S := ArrayOfChar, DateTime;

TYPE
    TEST = Testing.TEST;
    DATETIME = DateTime.DATETIME;
    BufWriter = RECORD(Type.Stream)
        buf : ARRAY 128 OF CHAR;
        pos : LENGTH;
    END;

CONST
    M = "TestDateTime";

PROCEDURE (VAR w : BufWriter) WriteChar*(ch : CHAR);
BEGIN
    IF w.pos < LEN(w.buf) - 1 THEN
        w.buf[w.pos] := ch;
        INC(w.pos);
        w.buf[w.pos] := Char.NUL;
    END;
END WriteChar;

PROCEDURE FormatToBuf(d : DATETIME; fmt- : ARRAY OF CHAR; VAR out : ARRAY OF CHAR);
VAR w : BufWriter;
BEGIN
    w.pos := 0;
    w.buf[0] := Char.NUL;
    DateTime.Format(w, d, fmt);
    S.Assign(out, w.buf);
END FormatToBuf;

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestEncodeDecode;
    VAR
        d, d2 : DATETIME;
        year, month, day, hour, min, sec, msec, m : INTEGER;
    BEGIN
        (* TryEncodeDate & EncodeDate invalid inputs *)
        Assert(~DateTime.TryEncodeDate(d, 0, 1, 1), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, -1, 1, 1), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 10000, 1, 1), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 0, 1), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 13, 31), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 12, 0), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 12, 32), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 4, 31), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 6, 31), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 9, 31), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2020, 11, 31), __LINE__);
        Assert(DateTime.EncodeDate(2020, 12, 32) = DateTime.ERROR, __LINE__);
        Assert(DateTime.EncodeDate(2020, 13, 31) = DateTime.ERROR, __LINE__);

        (* Leap year rules: div 4, div 100, div 400 *)
        Assert(DateTime.TryEncodeDate(d, 2020, 2, 29), __LINE__);
        Assert(DateTime.TryEncodeDate(d, 2000, 2, 29), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2019, 2, 29), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 1900, 2, 29), __LINE__);
        Assert(~DateTime.TryEncodeDate(d, 2100, 2, 29), __LINE__);
        Assert(DateTime.TryEncodeDate(d, 1900, 2, 28), __LINE__);
        Assert(DateTime.TryEncodeDate(d, 2020, 12, 31), __LINE__);
        Assert(DateTime.EncodeDate(2020, 12, 31) # DateTime.ERROR, __LINE__);

        (* Min/max date boundaries & DecodeDate *)
        d := DateTime.EncodeDate(1, 1, 1);
        Assert(d # DateTime.ERROR, __LINE__);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 1) & (month = 1) & (day = 1), __LINE__);

        d := DateTime.EncodeDate(9999, 12, 31);
        Assert(d # DateTime.ERROR, __LINE__);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 9999) & (month = 12) & (day = 31), __LINE__);

        (* Round-trip all 12 months including Jan/Feb shift in RataDie *)
        FOR m := 1 TO 12 DO
            d := DateTime.EncodeDate(2020, m, 15);
            Assert(d # DateTime.ERROR, __LINE__);
            DateTime.DecodeDate(d, year, month, day);
            Assert((year = 2020) & (month = m) & (day = 15), __LINE__);
        END;

        d := DateTime.EncodeDate(2011, 11, 18);
        Assert(d # DateTime.ERROR, __LINE__);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 2011) & (month = 11) & (day = 18), __LINE__);

        (* TryEncodeDateTime & EncodeDateTime *)
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 2, 30, 0, 0, 0, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, -1, 0, 0, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 24, 0, 0, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, -1, 0, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, 60, 0, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, 0, -1, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, 0, 60, 0), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, 0, 0, -1), __LINE__);
        Assert(~DateTime.TryEncodeDateTime(d, 2020, 1, 1, 0, 0, 0, 1000), __LINE__);
        Assert(DateTime.EncodeDateTime(2020, 1, 1, 24, 0, 0, 0) = DateTime.ERROR, __LINE__);

        (* DecodeTime & DecodeDateTime *)
        Assert(DateTime.TryEncodeDateTime(d, 2019, 11, 15, 0, 0, 0, 0), __LINE__);
        DateTime.DecodeTime(d, hour, min, sec, msec);
        Assert((hour = 0) & (min = 0) & (sec = 0) & (msec = 0), __LINE__);

        Assert(DateTime.TryEncodeDateTime(d, 2020, 2, 29, 23, 59, 59, 999), __LINE__);
        DateTime.DecodeDateTime(d, year, month, day, hour, min, sec, msec);
        Assert((year = 2020) & (month = 2) & (day = 29), __LINE__);
        Assert((hour = 23) & (min = 59) & (sec = 59) & (msec = 999), __LINE__);

        (* DateTimeToDate strips time component *)
        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 567);
        d2 := DateTime.DateTimeToDate(d);
        Assert(d2 = DateTime.EncodeDate(2019, 11, 15), __LINE__);
        Assert(DateTime.DateTimeToDate(d2) = d2, __LINE__);
    END TestEncodeDecode;

    PROCEDURE TestIncDec;
    VAR
        d : DATETIME;
    BEGIN
        (* Direct IncYear & DecYear including leap day clamping *)
        d := DateTime.EncodeDateTime(2020, 2, 29, 10, 20, 30, 400);
        Assert(DateTime.IncYear(d, 1) = DateTime.EncodeDateTime(2021, 2, 28, 10, 20, 30, 400), __LINE__);
        Assert(DateTime.IncYear(d, 4) = DateTime.EncodeDateTime(2024, 2, 29, 10, 20, 30, 400), __LINE__);
        Assert(DateTime.DecYear(d, 1) = DateTime.EncodeDateTime(2019, 2, 28, 10, 20, 30, 400), __LINE__);
        Assert(DateTime.DecYear(d, 4) = DateTime.EncodeDateTime(2016, 2, 29, 10, 20, 30, 400), __LINE__);

        d := DateTime.EncodeDate(2000, 2, 29);
        Assert(DateTime.IncYear(d, 100) = DateTime.EncodeDate(2100, 2, 28), __LINE__);

        (* Direct IncMonth & DecMonth: clamping & year rollover *)
        Assert(DateTime.IncMonth(DateTime.EncodeDate(2020, 1, 31), 1) = DateTime.EncodeDate(2020, 2, 29), __LINE__);
        Assert(DateTime.IncMonth(DateTime.EncodeDate(2019, 1, 31), 1) = DateTime.EncodeDate(2019, 2, 28), __LINE__);
        Assert(DateTime.IncMonth(DateTime.EncodeDate(2020, 1, 31), 3) = DateTime.EncodeDate(2020, 4, 30), __LINE__);
        Assert(DateTime.IncMonth(DateTime.EncodeDate(2019, 11, 15), 3) = DateTime.EncodeDate(2020, 2, 15), __LINE__);
        Assert(DateTime.IncMonth(DateTime.EncodeDate(2019, 11, 15), 26) = DateTime.EncodeDate(2022, 1, 15), __LINE__);

        Assert(DateTime.DecMonth(DateTime.EncodeDate(2020, 3, 31), 1) = DateTime.EncodeDate(2020, 2, 29), __LINE__);
        Assert(DateTime.DecMonth(DateTime.EncodeDate(2019, 3, 31), 1) = DateTime.EncodeDate(2019, 2, 28), __LINE__);
        Assert(DateTime.DecMonth(DateTime.EncodeDate(2020, 5, 31), 1) = DateTime.EncodeDate(2020, 4, 30), __LINE__);
        Assert(DateTime.DecMonth(DateTime.EncodeDate(2020, 2, 15), 3) = DateTime.EncodeDate(2019, 11, 15), __LINE__);
        Assert(DateTime.DecMonth(DateTime.EncodeDate(2020, 2, 15), 26) = DateTime.EncodeDate(2017, 12, 15), __LINE__);

        (* Inc across units *)
        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Year, 1);
        Assert(d = DateTime.EncodeDateTime(2020, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDate(2020, 1, 15);
        DateTime.Inc(d, DateTime.Quarter, 1);
        Assert(d = DateTime.EncodeDate(2020, 4, 15), __LINE__);

        d := DateTime.EncodeDate(2020, 1, 15);
        DateTime.Inc(d, DateTime.Quarter, 4);
        Assert(d = DateTime.EncodeDate(2021, 1, 15), __LINE__);

        d := DateTime.EncodeDate(2020, 11, 30);
        DateTime.Inc(d, DateTime.Quarter, 1);
        Assert(d = DateTime.EncodeDate(2021, 2, 28), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Month, 12);
        Assert(d = DateTime.EncodeDateTime(2020, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Month, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 12, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Week, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 22, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Day, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 16, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Day, 64);
        Assert(d = DateTime.EncodeDateTime(2020, 1, 18, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Hour, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 17, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 23, 43, 20, 0);
        DateTime.Inc(d, DateTime.Hour, 2);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 16, 1, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0);
        DateTime.Inc(d, DateTime.Min, 30);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 17, 13, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 59, 45, 0);
        DateTime.Inc(d, DateTime.Sec, 30);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 17, 0, 15, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 59, 750);
        DateTime.Inc(d, DateTime.MSec, 500);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 44, 0, 250), __LINE__);

        (* Dec across units *)
        d := DateTime.EncodeDateTime(2020, 11, 15, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Year, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDate(2020, 4, 15);
        DateTime.Dec(d, DateTime.Quarter, 1);
        Assert(d = DateTime.EncodeDate(2020, 1, 15), __LINE__);

        d := DateTime.EncodeDate(2020, 5, 31);
        DateTime.Dec(d, DateTime.Quarter, 1);
        Assert(d = DateTime.EncodeDate(2020, 2, 29), __LINE__);

        d := DateTime.EncodeDate(2020, 1, 15);
        DateTime.Dec(d, DateTime.Quarter, 4);
        Assert(d = DateTime.EncodeDate(2019, 1, 15), __LINE__);

        d := DateTime.EncodeDateTime(2020, 11, 15, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Month, 12);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 12, 15, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Month, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 22, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Week, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 16, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Day, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2020, 1, 18, 16, 43, 20, 0);
        DateTime.Dec(d, DateTime.Day, 64);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 17, 43, 20, 0);
        DateTime.Dec(d, DateTime.Hour, 1);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 17, 13, 20, 0);
        DateTime.Dec(d, DateTime.Min, 30);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 17, 0, 15, 0);
        DateTime.Dec(d, DateTime.Sec, 30);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 59, 45, 0), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 44, 0, 250);
        DateTime.Dec(d, DateTime.MSec, 500);
        Assert(d = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 59, 750), __LINE__);
    END TestIncDec;

    PROCEDURE TestExtractAndTrunc;
    VAR
        d, start, end : DATETIME;
    BEGIN
        (* Extract all components *)
        d := DateTime.EncodeDateTime(1989, 6, 22, 14, 35, 47, 891);
        Assert(DateTime.Extract(d, DateTime.Year) = 1989, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Quarter) = 2, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Month) = 6, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Week) = 25, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Day) = 22, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Weekday) = 4, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Hour) = 14, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Min) = 35, __LINE__);
        Assert(DateTime.Extract(d, DateTime.Sec) = 47, __LINE__);
        Assert(DateTime.Extract(d, DateTime.MSec) = 891, __LINE__);

        (* All 4 quarters *)
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 1, 1), DateTime.Quarter) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 3, 31), DateTime.Quarter) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 4, 1), DateTime.Quarter) = 2, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 6, 30), DateTime.Quarter) = 2, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 7, 1), DateTime.Quarter) = 3, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 9, 30), DateTime.Quarter) = 3, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 10, 1), DateTime.Quarter) = 4, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 12, 31), DateTime.Quarter) = 4, __LINE__);

        (* All 7 weekdays: 2023-07-31 (Mon=1) through 2023-08-06 (Sun=0) *)
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 7, 31), DateTime.Weekday) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 1), DateTime.Weekday) = 2, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 2), DateTime.Weekday) = 3, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 3), DateTime.Weekday) = 4, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 4), DateTime.Weekday) = 5, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 5), DateTime.Weekday) = 6, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2023, 8, 6), DateTime.Weekday) = 0, __LINE__);

        (* WeekOf across all 4 century branches (c = 0, 1, 2, 3) *)
        Assert(DateTime.Extract(DateTime.EncodeDate(2005, 1, 1), DateTime.Week) = 53, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2020, 12, 31), DateTime.Week) = 53, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2021, 1, 4), DateTime.Week) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2150, 1, 1), DateTime.Week) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(1850, 1, 1), DateTime.Week) = 1, __LINE__);
        Assert(DateTime.Extract(DateTime.EncodeDate(2004, 12, 31), DateTime.Week) = 53, __LINE__);

        (* Trunc across Year, Quarter (all 4), Month, Week, Day, Hour, Min, Sec *)
        start := DateTime.EncodeDate(2011, 11, 18);
        end := DateTime.EncodeDate(2011, 8, 1);
        Assert(DateTime.Trunc(start, DateTime.Year) = DateTime.EncodeDate(2011, 1, 1), __LINE__);
        Assert(DateTime.Trunc(start, DateTime.Year) = DateTime.Trunc(end, DateTime.Year), __LINE__);
        Assert(DateTime.Trunc(start, DateTime.Month) # DateTime.Trunc(end, DateTime.Month), __LINE__);

        Assert(DateTime.Trunc(DateTime.EncodeDate(2020, 2, 15), DateTime.Quarter) = DateTime.EncodeDate(2020, 1, 1), __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDate(2020, 5, 15), DateTime.Quarter) = DateTime.EncodeDate(2020, 4, 1), __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDate(2020, 8, 15), DateTime.Quarter) = DateTime.EncodeDate(2020, 7, 1), __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDate(2020, 11, 15), DateTime.Quarter) = DateTime.EncodeDate(2020, 10, 1), __LINE__);

        start := DateTime.EncodeDate(2011, 11, 18);
        end := DateTime.EncodeDate(2011, 11, 1);
        Assert(DateTime.Trunc(start, DateTime.Month) = end, __LINE__);
        Assert(DateTime.Trunc(start, DateTime.Day) # DateTime.Trunc(end, DateTime.Day), __LINE__);

        start := DateTime.EncodeDate(2023, 8, 5);
        end := DateTime.EncodeDate(2023, 7, 31);
        Assert(DateTime.Trunc(start, DateTime.Week) = end, __LINE__);
        Assert(DateTime.Trunc(end, DateTime.Week) = end, __LINE__);
        Assert(DateTime.Trunc(start, DateTime.Week) # DateTime.Trunc(end, DateTime.Month), __LINE__);
        (* Sunday and non-midnight timestamps truncate to Monday 00:00:00.000 of the same ISO week *)
        Assert(DateTime.Trunc(DateTime.EncodeDateTime(2023, 8, 6, 12, 34, 56, 789), DateTime.Week) = end, __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDateTime(2023, 7, 31, 15, 30, 0, 0), DateTime.Week) = end, __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDateTime(2023, 8, 3, 23, 59, 59, 999), DateTime.Week) = end, __LINE__);
        Assert(DateTime.Trunc(DateTime.EncodeDate(2023, 8, 7), DateTime.Week) = DateTime.EncodeDate(2023, 8, 7), __LINE__);

        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 567);
        Assert(DateTime.Trunc(d, DateTime.Day) = DateTime.EncodeDateTime(2019, 11, 15, 0, 0, 0, 0), __LINE__);
        Assert(DateTime.Trunc(d, DateTime.Hour) = DateTime.EncodeDateTime(2019, 11, 15, 16, 0, 0, 0), __LINE__);
        Assert(DateTime.Trunc(d, DateTime.Min) = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 0, 0), __LINE__);
        Assert(DateTime.Trunc(d, DateTime.Sec) = DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 0), __LINE__);
    END TestExtractAndTrunc;

    PROCEDURE TestDiffAndSpan;
    VAR
        start, end, d : DATETIME;
        year, month, day : INTEGER;
    BEGIN
        (* Diff with addEndDay = FALSE, TRUE, and reversed order *)
        start := DateTime.EncodeDate(2011, 11, 18);
        end := DateTime.EncodeDate(2023, 8, 1);

        d := DateTime.Diff(start, end, FALSE);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 11) & (month = 8) & (day = 14), __LINE__);

        d := DateTime.Diff(start, end, TRUE);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 11) & (month = 8) & (day = 15), __LINE__);

        Assert(DateTime.Diff(end, start, FALSE) = DateTime.Diff(start, end, FALSE), __LINE__);

        (* Diff on short interval (< 1 year) must not return ERROR *)
        d := DateTime.Diff(DateTime.EncodeDate(2020, 1, 1), DateTime.EncodeDate(2020, 6, 1), FALSE);
        Assert(d # DateTime.ERROR, __LINE__);
        DateTime.DecodeDate(d, year, month, day);
        Assert((year = 0) & (month = 5) & (day = 2), __LINE__);

        (* Span for Year, Quarter, Month, Day *)
        Assert(DateTime.Span(start, end, DateTime.Year) = 11, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Quarter) = 46, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Month) = 140, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Day) = 4274, __LINE__);

        (* Reversed Span returns 0 for Year, Quarter, Month as well *)
        Assert(DateTime.Span(end, start, DateTime.Year) = 0, __LINE__);
        Assert(DateTime.Span(end, start, DateTime.Quarter) = 0, __LINE__);
        Assert(DateTime.Span(end, start, DateTime.Month) = 0, __LINE__);

        (* Short-interval and boundary Span for Year, Quarter, Month *)
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2020, 8, 15), DateTime.Year) = 0, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2020, 8, 15), DateTime.Quarter) = 2, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2020, 8, 15), DateTime.Month) = 7, __LINE__);

        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 14), DateTime.Year) = 0, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 14), DateTime.Quarter) = 3, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 14), DateTime.Month) = 11, __LINE__);

        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 15), DateTime.Year) = 1, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 15), DateTime.Quarter) = 4, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2020, 1, 15), DateTime.EncodeDate(2021, 1, 15), DateTime.Month) = 12, __LINE__);

        Assert(DateTime.Span(DateTime.EncodeDateTime(2020, 1, 15, 12, 0, 0, 0),
                             DateTime.EncodeDateTime(2020, 2, 15, 11, 59, 59, 999), DateTime.Month) = 0, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDateTime(2020, 1, 15, 12, 0, 0, 0),
                             DateTime.EncodeDateTime(2020, 2, 15, 12, 0, 0, 0), DateTime.Month) = 1, __LINE__);

        (* Equal dates produce 0 for all Span units *)
        Assert(DateTime.Span(start, start, DateTime.Year) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Quarter) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Month) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Day) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Hour) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Min) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.Sec) = 0, __LINE__);
        Assert(DateTime.Span(start, start, DateTime.MSec) = 0, __LINE__);

        (* Span for Hour, Min, Sec, MSec *)
        start := DateTime.EncodeDateTime(2023, 8, 1, 10, 15, 30, 250);
        end := DateTime.EncodeDateTime(2023, 8, 1, 12, 45, 50, 750);
        Assert(DateTime.Span(start, end, DateTime.Day) = 0, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Hour) = 2, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Min) = 150, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.Sec) = 9020, __LINE__);
        Assert(DateTime.Span(start, end, DateTime.MSec) = 9020500, __LINE__);

        (* Reversed Span clamps negative values to 0 *)
        Assert(DateTime.Span(end, start, DateTime.Hour) = 0, __LINE__);
        Assert(DateTime.Span(end, start, DateTime.Min) = 0, __LINE__);
        Assert(DateTime.Span(end, start, DateTime.Sec) = 0, __LINE__);
        Assert(DateTime.Span(end, start, DateTime.MSec) = 0, __LINE__);
        Assert(DateTime.Span(DateTime.EncodeDate(2023, 8, 2), DateTime.EncodeDate(2023, 8, 1), DateTime.Day) = 0, __LINE__);
    END TestDiffAndSpan;

    PROCEDURE TestNowAndToday;
    VAR
        now, today : DATETIME;
    BEGIN
        now := DateTime.Now();
        today := DateTime.Today();
        Assert(now # DateTime.ERROR, __LINE__);
        Assert(today # DateTime.ERROR, __LINE__);
        Assert(DateTime.Extract(now, DateTime.Year) >= 2020, __LINE__);
        Assert(today = DateTime.DateTimeToDate(today), __LINE__);
        Assert(DateTime.Extract(today, DateTime.Hour) = 0, __LINE__);
        Assert(DateTime.Extract(today, DateTime.Min) = 0, __LINE__);
        Assert(DateTime.Extract(today, DateTime.Sec) = 0, __LINE__);
        Assert(DateTime.Extract(today, DateTime.MSec) = 0, __LINE__);
        Assert(DateTime.Span(today, DateTime.Now(), DateTime.Day) <= 1, __LINE__);
    END TestNowAndToday;

    PROCEDURE TestFormat;
    VAR
        d : DATETIME;
        buf : ARRAY 128 OF CHAR;
        savedOffset : INTEGER;
    BEGIN
        (* Full date-time, week, literal text, literal %% *)
        d := DateTime.EncodeDateTime(2019, 11, 15, 16, 43, 20, 45);
        FormatToBuf(d, "%y-%m-%d %H:%M:%S.%f %%", buf);
        Assert(S.Compare(buf, "2019-11-15 16:43:20.045 %") = 0, __LINE__);

        FormatToBuf(d, "", buf);
        Assert(S.Compare(buf, "") = 0, __LINE__);

        FormatToBuf(d, "plain", buf);
        Assert(S.Compare(buf, "plain") = 0, __LINE__);

        (* %Y (2-digit year), %y (zero-padded 4-digit year), %W *)
        FormatToBuf(DateTime.EncodeDate(2005, 1, 1), "%Y %y %W", buf);
        Assert(S.Compare(buf, "05 2005 53") = 0, __LINE__);

        FormatToBuf(DateTime.EncodeDate(7, 3, 5), "%y-%m-%d", buf);
        Assert(S.Compare(buf, "0007-03-05") = 0, __LINE__);

        (* %I (12-hour clock) and %p (AM/PM) across all branches *)
        FormatToBuf(DateTime.EncodeDateTime(2020, 1, 1, 0, 5, 0, 0), "%I:%M %p", buf);
        Assert(S.Compare(buf, "12:05 AM") = 0, __LINE__);

        FormatToBuf(DateTime.EncodeDateTime(2020, 1, 1, 9, 30, 0, 0), "%I:%M %p", buf);
        Assert(S.Compare(buf, "09:30 AM") = 0, __LINE__);

        FormatToBuf(DateTime.EncodeDateTime(2020, 1, 1, 12, 0, 0, 0), "%I:%M %p", buf);
        Assert(S.Compare(buf, "12:00 PM") = 0, __LINE__);

        FormatToBuf(DateTime.EncodeDateTime(2020, 1, 1, 17, 45, 0, 0), "%I:%M %p", buf);
        Assert(S.Compare(buf, "05:45 PM") = 0, __LINE__);

        (* %b and %B for all 12 months *)
        FormatToBuf(DateTime.EncodeDate(2020, 1, 1), "%b %B", buf);  Assert(S.Compare(buf, "Jan January") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 2, 1), "%b %B", buf);  Assert(S.Compare(buf, "Feb February") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 3, 1), "%b %B", buf);  Assert(S.Compare(buf, "Mar March") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 4, 1), "%b %B", buf);  Assert(S.Compare(buf, "Apr April") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 5, 1), "%b %B", buf);  Assert(S.Compare(buf, "May May") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 6, 1), "%b %B", buf);  Assert(S.Compare(buf, "Jun June") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 7, 1), "%b %B", buf);  Assert(S.Compare(buf, "Jul July") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 8, 1), "%b %B", buf);  Assert(S.Compare(buf, "Aug August") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 9, 1), "%b %B", buf);  Assert(S.Compare(buf, "Sep September") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 10, 1), "%b %B", buf); Assert(S.Compare(buf, "Oct October") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 11, 1), "%b %B", buf); Assert(S.Compare(buf, "Nov November") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2020, 12, 1), "%b %B", buf); Assert(S.Compare(buf, "Dec December") = 0, __LINE__);

        (* %a, %A, %w for all 7 weekdays: Mon..Sat (1..6) and Sun (0) *)
        FormatToBuf(DateTime.EncodeDate(2023, 7, 31), "%a %A %w", buf); Assert(S.Compare(buf, "Mon Monday 1") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 1), "%a %A %w", buf);  Assert(S.Compare(buf, "Tue Tuesday 2") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 2), "%a %A %w", buf);  Assert(S.Compare(buf, "Wed Wednesday 3") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 3), "%a %A %w", buf);  Assert(S.Compare(buf, "Thu Thursday 4") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 4), "%a %A %w", buf);  Assert(S.Compare(buf, "Fri Friday 5") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 5), "%a %A %w", buf);  Assert(S.Compare(buf, "Sat Saturday 6") = 0, __LINE__);
        FormatToBuf(DateTime.EncodeDate(2023, 8, 6), "%a %A %w", buf);  Assert(S.Compare(buf, "Sun Sunday 0") = 0, __LINE__);

        (* Unknown % specifier and trailing % *)
        FormatToBuf(d, "%q", buf);
        Assert(S.Compare(buf, "%q") = 0, __LINE__);
        FormatToBuf(d, "a%qb", buf);
        Assert(S.Compare(buf, "a%qb") = 0, __LINE__);
        FormatToBuf(d, "100%", buf);
        Assert(S.Compare(buf, "100%") = 0, __LINE__);

        (* %Z timezone formatting *)
        savedOffset := DateTime.UTCOffset;
        DateTime.UTCOffset := 0;
        FormatToBuf(d, "%Z", buf);
        Assert(S.Compare(buf, "UTC+0") = 0, __LINE__);
        DateTime.UTCOffset := -2;
        FormatToBuf(d, "%Z", buf);
        Assert(S.Compare(buf, "UTC+2") = 0, __LINE__);
        DateTime.UTCOffset := 5;
        FormatToBuf(d, "%Z", buf);
        Assert(S.Compare(buf, "UTC-5") = 0, __LINE__);
        DateTime.UTCOffset := savedOffset;
    END TestFormat;

    PROCEDURE TestFromString;
    VAR
        d, exp : DATETIME;
        buf : ARRAY 128 OF CHAR;
        tabSrc : ARRAY 32 OF CHAR;
    BEGIN
        (* Date-only parsing *)
        exp := DateTime.EncodeDate(2020, 1, 1);
        DateTime.FromString(d, "2020-1-1 ", "%y-%m-%d");
        Assert(d = exp, __LINE__);

        exp := DateTime.EncodeDate(2020, 12, 31);
        DateTime.FromString(d, "2020-12-31", "%y-%m-%d");
        Assert(d = exp, __LINE__);

        (* %t whitespace: spaces and tabs *)
        DateTime.FromString(d, "  2020-12-31", "%t%y-%m-%d");
        Assert(d = exp, __LINE__);

        S.Assign(tabSrc, " 2020-12-31");
        tabSrc[0] := Char.TAB;
        DateTime.FromString(d, tabSrc, "%t%y-%m-%d");
        Assert(d = exp, __LINE__);

        (* %t requires at least one whitespace character *)
        DateTime.FromString(d, "2020-12-31", "%t%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        (* Date + time including %f milliseconds *)
        exp := DateTime.EncodeDateTime(2020, 12, 31, 18, 30, 0, 0);
        DateTime.FromString(d, "2020-12-31 18:30:00", "%y-%m-%d %H:%M:%S");
        Assert(d = exp, __LINE__);

        exp := DateTime.EncodeDateTime(2020, 12, 31, 8, 5, 9, 45);
        DateTime.FromString(d, "2020-12-31 08:5:09.045", "%y-%m-%d %H:%M:%S.%f");
        Assert(d = exp, __LINE__);

        exp := DateTime.EncodeDateTime(2020, 12, 31, 8, 0, 0, 0);
        DateTime.FromString(d, "2020-12-31 08", "%y-%m-%d %H");
        Assert(d = exp, __LINE__);

        exp := DateTime.EncodeDateTime(2020, 12, 31, 8, 15, 0, 0);
        DateTime.FromString(d, "2020-12-31 08:15", "%y-%m-%d %H:%M");
        Assert(d = exp, __LINE__);

        (* FromSubString with non-zero start offset and out-of-bounds start *)
        exp := DateTime.EncodeDateTime(2023, 8, 15, 9, 5, 30, 250);
        DateTime.FromSubString(d, "prefix:2023-08-15 09:05:30.250", "%y-%m-%d %H:%M:%S.%f", 7);
        Assert(d = exp, __LINE__);
        DateTime.FromSubString(d, "2023-08-15", "%y-%m-%d", 100);
        Assert(d = DateTime.ERROR, __LINE__);

        (* %% escaped percent matching *)
        exp := DateTime.EncodeDate(2020, 12, 31);
        DateTime.FromString(d, "2020%12%31", "%y%%%m%%%d");
        Assert(d = exp, __LINE__);
        DateTime.FromString(d, "2020-12-31", "%y%%%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        (* Error cases *)
        DateTime.FromString(d, "2020-1-33", "%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2019-02-29", "%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, " 2020-12-31", "%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020/12/31", "%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31 18:30:", "%y-%m-%d %H:%M:%S");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31 24:00:00", "%y-%m-%d %H:%M:%S");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31 12:60:00", "%y-%m-%d %H:%M:%S");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31 12:00:60", "%y-%m-%d %H:%M:%S");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31 12:00:00.1000", "%y-%m-%d %H:%M:%S.%f");
        Assert(d = DateTime.ERROR, __LINE__);

        (* Duplicate specifier, unknown specifier, missing required date parts *)
        DateTime.FromString(d, "2020-2020-12-31", "%y-%y-%m-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12-31", "%y-%q-%d");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "2020-12", "%y-%m");
        Assert(d = DateTime.ERROR, __LINE__);

        DateTime.FromString(d, "12:30:00", "%H:%M:%S");
        Assert(d = DateTime.ERROR, __LINE__);

        (* Format -> FromString round-trip *)
        exp := DateTime.EncodeDateTime(2024, 2, 29, 23, 59, 58, 765);
        FormatToBuf(exp, "%y-%m-%dT%H:%M:%S.%f", buf);
        DateTime.FromString(d, buf, "%y-%m-%dT%H:%M:%S.%f");
        Assert(d = exp, __LINE__);
    END TestFromString;

BEGIN
    Testing.Begin(test, M);

    TestEncodeDecode();
    TestIncDec();
    TestExtractAndTrunc();
    TestDiffAndSpan();
    TestNowAndToday();
    TestFormat();
    TestFromString();

    Testing.End(test);
END Run;

END TestDateTime.
