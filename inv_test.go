package sliding_test

import (
    "fmt"
    "slices"
    "testing"
    "github.com/flxch/sliding"
)


func TestAggregateInv_SlidingSum(t *testing.T) {
    elems := []testcaseElement{
        sliding.NewElement(sliding.NewTimestampCounter(1), 10),
        sliding.NewElement(sliding.NewTimestampCounter(2), 20),
        sliding.NewElement(sliding.NewTimestampCounter(3), 30),
        sliding.NewElement(sliding.NewTimestampCounter(4), 40),
        sliding.NewElement(sliding.NewTimestampCounter(5), 50),
    }
    windows := []testcaseWindow{ // windows: [1,3], [2,4], [3,5]
        sliding.NewWindow(sliding.NewTimestampCounter(1), sliding.NewTimestampCounter(3)),
        sliding.NewWindow(sliding.NewTimestampCounter(2), sliding.NewTimestampCounter(4)),
        sliding.NewWindow(sliding.NewTimestampCounter(3), sliding.NewTimestampCounter(5)),
    }
    expected := []int{10 + 20 + 30, 20 + 30 + 40, 30 + 40 + 50}

    in := make(chan testcaseElement, len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (testcaseWindow, bool) {
        if winIdx >= len(windows) {
            return testcaseWindow{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, len(windows))
    sliding.AggregateInv(in, out, func(a, b int) int { return a + b }, func(a, b int) int { return a - b }, 0, ws)

    for i, exp := range expected {
        if got := <-out; got != exp {
            t.Errorf("window %d: got %d, want %d", i, got, exp)
        }
    }
    close(out)
}

func TestAggregateInv_EmptyWindow(t *testing.T) {
    elems := []testcaseElement{
        sliding.NewElement(sliding.NewTimestampCounter(1), 10),
        sliding.NewElement(sliding.NewTimestampCounter(2), 20),
    }
    windows := []testcaseWindow{ // window after all elements
        sliding.NewWindow(sliding.NewTimestampCounter(10), sliding.NewTimestampCounter(12)),
    }

    in := make(chan testcaseElement, len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (testcaseWindow, bool) {
        if winIdx >= len(windows) {
            return testcaseWindow{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, len(windows))
    sliding.AggregateInv(in, out, func(a, b int) int { return a + b }, func(a, b int) int { return a - b }, 0, ws)

    if got := <-out; got != 0 {
        t.Errorf("empty window: got %d, want 0", got)
    }
    close(out)
}


func TestAggregateInv(t *testing.T) {
    for i, tc := range testcasesAssoc {
        res, err := runAggregateInvTest(tc.op, tc.inv, tc.elems, tc.windows)
        if err != nil {
            t.Errorf("#%d: %v", i, err)
        } else if !slices.Equal(res, tc.expected) {
            t.Errorf("#%d: expected %v, got %v", i, tc.expected, res)
        }
    }
}

func TestAggregateInv_Random(t *testing.T) {
    opcount, invcount := 0, 0
    tc := randomTestcase(func(s, t int) int { opcount++; return s + t }, func(s, t int) int { invcount++; return s - t }, 10000, 5000, 100)
    res, err := runAggregateInvTest(tc.op, tc.inv, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op and inv applications: %d + %d = %d", opcount, invcount, opcount + invcount)
}

func FuzzAggregateInv(f *testing.F) {
    f.Add(10, 3, 1)
    f.Add(100, 10, 5)
    f.Fuzz(func(t *testing.T, n, s, d int) {
        if n <= 0 || s <= 0 || d <= 0 || n > 1000 || s > 100 || d > 50 {
            return
        }
        tc := fixedTestcase(func(a, b int) int { return a + b }, func(a, b int) int { return a - b }, n, s, d)
        res, err := runAggregateInvTest(tc.op, tc.inv, tc.elems, tc.windows)
        if err != nil {
            t.Fatalf("unexpected error: %v", err)
        }
        if !slices.Equal(res, tc.expected) {
            t.Errorf("expected %v, got %v", tc.expected, res)
        }
    })
}

func TestAggregateInv_Fixed(t *testing.T) {
    opcount, invcount := 0, 0
    tc := fixedTestcase(func(s, t int) int { opcount++; return s + t }, func(s, t int) int { invcount++; return s - t }, 10000, 1000, 10)
    res, err := runAggregateTest(tc.op, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op and inv applications: %d + %d = %d", opcount, invcount, opcount + invcount)
}

func runAggregateInvTest[TS sliding.Timestamp[T], T, D any](op, inv sliding.Op[D], elems []sliding.Element[TS, T, D], windows []sliding.Window[T]) (res []D, err error) {
    in := make(chan sliding.Element[TS, T, D], 0)
    go func() {
        for _, elem := range elems {
            in <- elem
        }
        close(in)
    }()

    out := make(chan D, 0)
    wait := make(chan struct{}, 0)
    go func() {
        for s := range out {
            res = append(res, s)
        }
        close(wait)
    }()

    var d int
    next := func() (sliding.Window[T], bool) {
        if d >= len(windows) {
            return sliding.Window[T]{}, false
        }
        defer func() { d++ }()
        return windows[d], true
    }

    // Convert panic into error.
    defer func() {
        if r := recover(); r != nil {
            err = fmt.Errorf("panic: %v", r)
        }
    }()

    var z D
    sliding.AggregateInv(in, out, op, inv, z, next)

    close(out)
    <-wait

    return res, err
}


/*
import (
    "bytes"
    "github.com/flxch/pipeline"
)

func TestAggregationInv(t *testing.T) {
    for i, tc := range aggregationInvTestcases {
        res, err := runAggregationInvTest(tc.op, tc.inv, tc.elems, tc.windows)
        if err != nil {
            t.Errorf("#%d: %v", i, err)
        } else if !slices.Equal(res, tc.expected) {
            t.Errorf("#%d: expected %v, got %v", i, tc.expected, res)
        }
    }
}


func runAggregationInvTest(op, inv sliding.Op[int], elems []int, windows []sliding.Window) ([]int, error) {
    inbuf := bytes.NewBuffer([]byte{})
    for _, n := range elems {
        inbuf.WriteByte(byte(n))
    }
    outbuf := bytes.NewBuffer(nil)

    p := pipeline.New(nil, 1, 1, 0)
    inch := pipeline.AddSpout(p, "input", inbuf,
        func(in []byte) (byte, error) { return in[0], nil })
    w := -1
    aggreg := sliding.NewAggregationInv(inch,
        func(s, t byte) byte { return s + t },
        func(s, t byte) byte { return s - t },
        func() (sliding.Window, bool) {
            w++
            if w >= len(windows)  {
                return sliding.Window{}, false
            }
            return windows[w], true
        })
    outch := pipeline.AddStage(p, "aggregation", inch, aggreg.Step)
    pipeline.AddSink(p, "output", outch, outbuf,
        func(data byte) ([]byte, error) { return []byte{data}, nil })

    p.Run()
    for inbuf.Len() > 0 { }
    if err := p.Close(); err != nil {
        return nil, err
    }

    res := make([]int, outbuf.Len())
    for i, n := range outbuf.Bytes() {
        res[i] = int(n)
    }
    return res, nil
}
*/
