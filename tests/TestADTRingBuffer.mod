MODULE TestADTRingBuffer;

IMPORT Testing := O2Testing IN Std;
IMPORT IntPair := ADTPair(INTEGER, INTEGER) IN Std;
IMPORT ZeroBuffer := ADTRingBuffer(INTEGER, 1) IN Std;
IMPORT TinyBuffer := ADTRingBuffer(INTEGER, 2) IN Std;
IMPORT IntBuffer := ADTRingBuffer(INTEGER, 8) IN Std;
IMPORT PairBuffer := ADTRingBuffer(IntPair.Pair, 4) IN Std;

TYPE
    TEST = Testing.TEST;

CONST
    M = "TestADTRingBuffer";

PROCEDURE Run* (VAR test: TEST);
    PROCEDURE Assert(b: BOOLEAN; id: LONGINT);
    BEGIN
        Testing.Assert(test, b, M, id);
    END Assert;

    PROCEDURE TestBoundarySizes;
    VAR
        zbuf : ZeroBuffer.RingBuffer;
        tbuf : TinyBuffer.RingBuffer;
        i, val : INTEGER;
    BEGIN
        (* Size = 1: power of 2 with Capacity = 0 *)
        ZeroBuffer.Init(zbuf);
        Assert(ZeroBuffer.Size = 1, __LINE__);
        Assert(zbuf.Capacity() = 0, __LINE__);
        Assert(zbuf.Size() = 0, __LINE__);
        Assert(~zbuf.Push(42), __LINE__);
        val := 99;
        Assert(~zbuf.Pop(val) & (val = 99), __LINE__);
        Assert(~zbuf.Peek(0, val) & (val = 99), __LINE__);
        zbuf.Clear();
        Assert(zbuf.Size() = 0, __LINE__);

        (* Size = 2: Capacity = 1, wraps on every push/pop *)
        TinyBuffer.Init(tbuf);
        Assert(TinyBuffer.Size = 2, __LINE__);
        Assert(tbuf.Capacity() = 1, __LINE__);
        Assert(tbuf.Size() = 0, __LINE__);
        FOR i := 1 TO 10 DO
            Assert(tbuf.Push(i * 10), __LINE__);
            Assert(tbuf.Size() = 1, __LINE__);
            Assert(~tbuf.Push(999), __LINE__);
            Assert(tbuf.Peek(0, val) & (val = i * 10), __LINE__);
            Assert(~tbuf.Peek(1, val), __LINE__);
            Assert(tbuf.Pop(val) & (val = i * 10), __LINE__);
            Assert(tbuf.Size() = 0, __LINE__);
            Assert(~tbuf.Pop(val), __LINE__);
        END;
    END TestBoundarySizes;

    PROCEDURE TestIntBufferCore;
    VAR
        buf : IntBuffer.RingBuffer;
        i, val : INTEGER;
        ret : BOOLEAN;
    BEGIN
        IntBuffer.Init(buf);

        Assert(IntBuffer.Size = 8, __LINE__);
        Assert(buf.Capacity() = 7, __LINE__);
        Assert(buf.Size() = 0, __LINE__);

        (* Empty Pop and Peek leave output untouched *)
        val := -1;
        Assert(~buf.Pop(val) & (val = -1), __LINE__);
        Assert(~buf.Peek(0, val) & (val = -1), __LINE__);

        (* Clear on empty buffer *)
        buf.Clear();
        Assert(buf.Size() = 0, __LINE__);

        (* Fill to full capacity *)
        FOR i := 0 TO IntBuffer.Size - 2 DO
            Assert(buf.Push(i + 1), __LINE__);
            Assert(buf.Size() = i + 1, __LINE__);
        END;
        Assert(buf.Size() = buf.Capacity(), __LINE__);
        (* Full push returns FALSE and preserves existing elements *)
        Assert(~buf.Push(8), __LINE__);
        Assert(buf.Size() = buf.Capacity(), __LINE__);

        (* Peek all elements non-destructively *)
        FOR i := 0 TO 6 DO
            Assert(buf.Peek(CARDINAL(i), val) & (val = i + 1), __LINE__);
        END;
        val := -99;
        Assert(~buf.Peek(7, val) & (val = -99), __LINE__);
        Assert(~buf.Peek(100, val) & (val = -99), __LINE__);
        Assert(buf.Size() = 7, __LINE__);

        (* Pop 3 and Push 3 to force wrap-around (tail < head) *)
        ret := buf.Pop(val); Assert(ret & (val = 1), __LINE__);
        ret := buf.Pop(val); Assert(ret & (val = 2), __LINE__);
        ret := buf.Pop(val); Assert(ret & (val = 3), __LINE__);
        Assert(buf.Size() = 4, __LINE__);

        FOR i := 0 TO 2 DO
            Assert(buf.Push(10 + i), __LINE__);
        END;
        Assert(buf.Size() = 7, __LINE__);
        Assert(~buf.Push(999), __LINE__);

        (* Peek across wrap-around boundary *)
        Assert(buf.Peek(0, val) & (val = 4), __LINE__);
        Assert(buf.Peek(1, val) & (val = 5), __LINE__);
        Assert(buf.Peek(2, val) & (val = 6), __LINE__);
        Assert(buf.Peek(3, val) & (val = 7), __LINE__);
        Assert(buf.Peek(4, val) & (val = 10), __LINE__);
        Assert(buf.Peek(5, val) & (val = 11), __LINE__);
        Assert(buf.Peek(6, val) & (val = 12), __LINE__);
        Assert(~buf.Peek(7, val), __LINE__);

        (* Drain completely and verify FIFO order and empty state *)
        FOR i := 4 TO 7 DO
            Assert(buf.Pop(val) & (val = i), __LINE__);
        END;
        FOR i := 10 TO 12 DO
            Assert(buf.Pop(val) & (val = i), __LINE__);
        END;
        Assert(buf.Size() = 0, __LINE__);
        Assert(~buf.Pop(val), __LINE__);
        Assert(~buf.Peek(0, val), __LINE__);

        (* Clear on non-empty wrapped buffer resets state cleanly *)
        FOR i := 1 TO 5 DO Assert(buf.Push(i), __LINE__) END;
        Assert(buf.Pop(val) & (val = 1), __LINE__);
        Assert(buf.Pop(val) & (val = 2), __LINE__);
        FOR i := 6 TO 9 DO Assert(buf.Push(i), __LINE__) END;
        Assert(buf.Size() = 7, __LINE__);

        buf.Clear();
        Assert(buf.Size() = 0, __LINE__);
        Assert(~buf.Pop(val), __LINE__);
        Assert(~buf.Peek(0, val), __LINE__);
        FOR i := 1 TO 7 DO Assert(buf.Push(i * 100), __LINE__) END;
        Assert(buf.Size() = 7, __LINE__);
        Assert(buf.Peek(0, val) & (val = 100), __LINE__);
        Assert(buf.Peek(6, val) & (val = 700), __LINE__);

        (* Re-Init resets non-empty buffer *)
        IntBuffer.Init(buf);
        Assert(buf.Size() = 0, __LINE__);
        Assert(~buf.Pop(val), __LINE__);
    END TestIntBufferCore;

    PROCEDURE TestWrapAroundStress;
    VAR
        buf : IntBuffer.RingBuffer;
        nextPush, nextPop, round, k, val : INTEGER;
    BEGIN
        IntBuffer.Init(buf);
        nextPush := 0;
        nextPop := 0;

        (* 25 rounds of pushing 5 and popping 5 (125 items across an 8-slot ring) *)
        FOR round := 0 TO 24 DO
            FOR k := 0 TO 4 DO
                Assert(buf.Push(nextPush), __LINE__);
                INC(nextPush);
            END;
            Assert(buf.Size() = 5, __LINE__);
            FOR k := 0 TO 4 DO
                Assert(buf.Peek(CARDINAL(k), val) & (val = nextPop + k), __LINE__);
            END;
            FOR k := 0 TO 4 DO
                Assert(buf.Pop(val) & (val = nextPop), __LINE__);
                INC(nextPop);
            END;
            Assert(buf.Size() = 0, __LINE__);
        END;
        Assert(~buf.Pop(val), __LINE__);
    END TestWrapAroundStress;

    PROCEDURE TestPairBuffer;
    VAR
        pbuf : PairBuffer.RingBuffer;
        p, out : IntPair.Pair;
    BEGIN
        PairBuffer.Init(pbuf);
        Assert(PairBuffer.Size = 4, __LINE__);
        Assert(pbuf.Capacity() = 3, __LINE__);
        Assert(pbuf.Size() = 0, __LINE__);

        p.first := 1; p.second := 10; Assert(pbuf.Push(p), __LINE__);
        p.first := 2; p.second := 20; Assert(pbuf.Push(p), __LINE__);
        p.first := 3; p.second := 30; Assert(pbuf.Push(p), __LINE__);
        p.first := 4; p.second := 40; Assert(~pbuf.Push(p), __LINE__);
        Assert(pbuf.Size() = 3, __LINE__);

        Assert(pbuf.Pop(out) & (out.first = 1) & (out.second = 10), __LINE__);
        Assert(pbuf.Push(p), __LINE__);
        Assert(pbuf.Size() = 3, __LINE__);

        Assert(pbuf.Peek(0, out) & (out.first = 2) & (out.second = 20), __LINE__);
        Assert(pbuf.Peek(1, out) & (out.first = 3) & (out.second = 30), __LINE__);
        Assert(pbuf.Peek(2, out) & (out.first = 4) & (out.second = 40), __LINE__);
        Assert(~pbuf.Peek(3, out), __LINE__);

        Assert(pbuf.Pop(out) & (out.first = 2) & (out.second = 20), __LINE__);
        Assert(pbuf.Pop(out) & (out.first = 3) & (out.second = 30), __LINE__);
        Assert(pbuf.Pop(out) & (out.first = 4) & (out.second = 40), __LINE__);
        Assert(~pbuf.Pop(out), __LINE__);

        pbuf.Clear();
        Assert(pbuf.Size() = 0, __LINE__);
    END TestPairBuffer;

BEGIN
    Testing.Begin(test, M);

    TestBoundarySizes();
    TestIntBufferCore();
    TestWrapAroundStress();
    TestPairBuffer();

    Testing.End(test);
END Run;

END TestADTRingBuffer.
