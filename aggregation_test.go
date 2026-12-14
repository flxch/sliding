package sliding_test

import (
    "fmt"
    "slices"
    "testing"
    "time"
    "github.com/flxch/sliding"
)


func TestAggregate_SimpleWindows(t *testing.T) {
    elems := []testcaseElement{ // timestamps: 1, 2, 3, 4, 5, 6, 7, 8, 9
        sliding.NewElement(sliding.NewTimestampCounter(1), 10),
        sliding.NewElement(sliding.NewTimestampCounter(2), 20),
        sliding.NewElement(sliding.NewTimestampCounter(3), 30),
        sliding.NewElement(sliding.NewTimestampCounter(4), 40),
        sliding.NewElement(sliding.NewTimestampCounter(5), 50),
        sliding.NewElement(sliding.NewTimestampCounter(6), 60),
        sliding.NewElement(sliding.NewTimestampCounter(7), 70),
        sliding.NewElement(sliding.NewTimestampCounter(8), 80),
        sliding.NewElement(sliding.NewTimestampCounter(9), 90),
    }
    windows := []testcaseWindow{ // windows: [1,3], [4,6], [7,9]
        sliding.NewWindow(sliding.NewTimestampCounter(1), sliding.NewTimestampCounter(3)),
        sliding.NewWindow(sliding.NewTimestampCounter(4), sliding.NewTimestampCounter(6)),
        sliding.NewWindow(sliding.NewTimestampCounter(7), sliding.NewTimestampCounter(9)),
    }
    expected := []int{10 + 20 + 30, 40 + 50 + 60, 70 + 80 + 90}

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
    sliding.Aggregate(in, out, func(a, b int) int { return a + b }, 0, ws)

    for i, exp := range expected {
        if got := <-out; got != exp {
            t.Errorf("window %d: got %d, want %d", i, got, exp)
        }
    }
    close(out)
}

func TestAggregate_EmptyWindow(t *testing.T) {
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
    sliding.Aggregate(in, out, func(a, b int) int { return a + b }, 0, ws)

    if got := <-out; got != 0 {
        t.Errorf("empty window: got %d, want 0", got)
    }
    close(out)
}

func TestAggregate_WindowOnBoundary(t *testing.T) {
    elems := []testcaseElement{
        sliding.NewElement(sliding.NewTimestampCounter(5), 100),
        sliding.NewElement(sliding.NewTimestampCounter(6), 200),
        sliding.NewElement(sliding.NewTimestampCounter(7), 300),
    }
    windows := []testcaseWindow{ // window exactly matches all elements
        sliding.NewWindow(sliding.NewTimestampCounter(5), sliding.NewTimestampCounter(7)),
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
    sliding.Aggregate(in, out, func(a, b int) int { return a + b }, 0, ws)

    if got := <-out; got != 600 {
        t.Errorf("boundary window: got %d, want 600", got)
    }
    close(out)
}

func TestAggregate_OverlappingWindows(t *testing.T) {
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(sliding.NewTimestampCounter(1), 1),
        sliding.NewElement(sliding.NewTimestampCounter(2), 2),
        sliding.NewElement(sliding.NewTimestampCounter(3), 3),
        sliding.NewElement(sliding.NewTimestampCounter(4), 4),
    }
    windows := []sliding.Window[sliding.TimestampCounter]{ // overlapping windows: [1,3], [2,4]
        sliding.NewWindow(sliding.NewTimestampCounter(1), sliding.NewTimestampCounter(3)),
        sliding.NewWindow(sliding.NewTimestampCounter(2), sliding.NewTimestampCounter(4)),
    }
    expected := []int{1 + 2 + 3, 2 + 3 + 4}

    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, len(windows))
    sliding.Aggregate(in, out, func(a, b int) int { return a + b }, 0, ws)

    for i, exp := range expected {
        if got := <-out; got != exp {
            t.Errorf("overlapping window %d: got %d, want %d", i, got, exp)
        }
    }
    close(out)
}

func TestAggregate_WallclockString(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(3*time.Minute)), "C"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(4*time.Minute)), "D"),
    }
    windows := []sliding.Window[sliding.TimestampWallclock]{ // windows: [12:01, 12:02], [12:03, 12:04]
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))),
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(3*time.Minute)), sliding.NewTimestampWallclock(base.Add(4*time.Minute))),
    }
    expected := []string{"AB", "CD"}

    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, len(windows))
    sliding.Aggregate(in, out, func(a, b string) string { return a + b }, "", ws)

    for i, exp := range expected {
        if got := <-out; got != exp {
            t.Errorf("wallclock window %d: got %q, want %q", i, got, exp)
        }
    }
    close(out)
}

func TestAggregate_WallclockString_EmptyWindow(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
    }
    windows := []sliding.Window[sliding.TimestampWallclock]{ // window after all elements
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(11*time.Minute)), sliding.NewTimestampWallclock(base.Add(12*time.Minute))),
    }

    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, len(windows))
    sliding.Aggregate(in, out, func(a, b string) string { return a + b }, "", ws)

    if got := <-out; got != "" {
        t.Errorf("empty window: got %q, want \"\"", got)
    }
    close(out)
}

func TestAggregate_WallclockString_WindowDoesNotMove(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
    }
    windows := []sliding.Window[sliding.TimestampWallclock]{ // wame window repeated
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))), // AB
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))), // AB
    }
    expected := []string{"AB", "AB"}

    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, len(windows))
    go sliding.Aggregate(in, out, func(a, b string) string { return a + b }, "", ws)

    for i, exp := range expected {
        if got := <-out; got != exp {
            t.Errorf("window does not move %d: got %q, want %q", i, got, exp)
        }
    }
    close(out)
}


func TestAggregate(t *testing.T) {
    for i, tc := range testcasesAssoc {
        res, err := runAggregateTest(tc.op, tc.elems, tc.windows)
        if err != nil {
            t.Errorf("#%d: %v", i, err)
        } else if !slices.Equal(res, tc.expected) {
            t.Errorf("#%d: expected %v, got %v", i, tc.expected, res)
        }
    }
}

func TestAggregate_Random(t *testing.T) {
    count := 0
    tc := randomTestcase(func(s, t int) int { count++; return s + t }, nil, 10000, 5000, 100)
    res, err := runAggregateTest(tc.op, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op applications: %d", count)
}

func TestAggregate_Fixed(t *testing.T) {
    count := 0
    tc := fixedTestcase(func(s, t int) int { count++; return s + t }, nil, 10000, 1000, 10)
    res, err := runAggregateTest(tc.op, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op applications: %d", count)
}


func FuzzAggregate(f *testing.F) {
    f.Add(10, 3, 1)
    f.Add(100, 10, 5)
    f.Fuzz(func(t *testing.T, n, s, d int) {
        if n <= 0 || s <= 0 || d <= 0 || n > 1000 || s > 100 || d > 50 {
            return
        }
        tc := fixedTestcase(func(a, b int) int { return a + b }, nil, n, s, d)
        res, err := runAggregateTest(tc.op, tc.elems, tc.windows)
        if err != nil {
            t.Fatalf("unexpected error: %v", err)
        }
        if !slices.Equal(res, tc.expected) {
            t.Errorf("expected %v, got %v", tc.expected, res)
        }
    })
}


func runAggregateTest[TS sliding.Timestamp[T], T, D any](op sliding.Op[D], elems []sliding.Element[TS, T, D], windows []sliding.Window[T]) (res []D, err error) {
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

    d := -1
    next := func() (sliding.Window[T], bool) {
        d++
        if d >= len(windows) {
            return sliding.Window[T]{}, false
        }
        return windows[d], true
    }

    // Convert panic into error.
    defer func() {
        if r := recover(); r != nil {
            err = fmt.Errorf("panic: %v", r)
        }
    }()
    var z D
    sliding.Aggregate(in, out, op, z, next)

    close(out)
    <-wait

    return res, err
}

/*

import (
    "bytes"
    "github.com/flxch/pipeline"
)

func TestAggregation(t *testing.T) {
    for i, tc := range aggregationTestcases {
        res, err := runAggregationTest(tc.op, tc.elems, tc.windows)
        if err != nil {
            t.Errorf("#%d: %v", i, err)
        } else if !slices.Equal(res, tc.expected) {
            t.Errorf("#%d: expected %v, got %v", i, tc.expected, res)
        }
    }
}

func runAggregationTest(op sliding.Op[int], elems []int, windows []sliding.Window) ([]int, error) {
    inbuf := bytes.NewBuffer([]byte{})
    for _, n := range elems {
        inbuf.WriteByte(byte(n))
    }
    outbuf := bytes.NewBuffer(nil)

    p := pipeline.New(nil, 1, 1, 0)
    inch := pipeline.AddSpout(p, "input", inbuf,
        func(in []byte) (byte, error) { return in[0], nil })
    w := -1
    aggreg := sliding.NewAggregation(inch,
        func(s, t byte) byte { return s + t },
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

