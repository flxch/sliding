package sliding_test

import (
    "testing"
    "time"
    "github.com/flxch/sliding"
)


func TestAggregate_SimpleWindows(t *testing.T) {
    // Elements: timestamps 1, 2, 3, 4, 5, 6, 7, 8, 9
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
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
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Windows: [1,3], [4,6], EMPTY, [7,9]
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(sliding.NewTimestampCounter(1), sliding.NewTimestampCounter(3)),
        sliding.NewWindow(sliding.NewTimestampCounter(4), sliding.NewTimestampCounter(6)),
        sliding.NewWindow(sliding.NewTimestampCounter(7), sliding.NewTimestampCounter(9)),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, 3)
    go sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, func(a, b int) int { return a + b }, 0, ws)

    expected := []int{10 + 20 + 30, 40 + 50 + 60, 70 + 80 + 90}
    for i, exp := range expected {
        got := <-out
        if got != exp {
            t.Errorf("window %d: got %d, want %d", i, got, exp)
        }
    }
}

func TestAggregate_EmptyWindow(t *testing.T) {
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(sliding.NewTimestampCounter(1), 10),
        sliding.NewElement(sliding.NewTimestampCounter(2), 20),
    }
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Window after all elements
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(sliding.NewTimestampCounter(10), sliding.NewTimestampCounter(12)),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, 1)
    go sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, func(a, b int) int { return a + b }, 0, ws)

    got := <-out
    if got != 0 {
        t.Errorf("empty window: got %d, want 0", got)
    }
}

func TestAggregate_WindowOnBoundary(t *testing.T) {
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(sliding.NewTimestampCounter(5), 100),
        sliding.NewElement(sliding.NewTimestampCounter(6), 200),
        sliding.NewElement(sliding.NewTimestampCounter(7), 300),
    }
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Window exactly matches all elements
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(sliding.NewTimestampCounter(5), sliding.NewTimestampCounter(7)),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, 1)
    go sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, func(a, b int) int { return a + b }, 0, ws)

    got := <-out
    if got != 600 {
        t.Errorf("boundary window: got %d, want 600", got)
    }
}

func TestAggregate_OverlappingWindows(t *testing.T) {
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(sliding.NewTimestampCounter(1), 1),
        sliding.NewElement(sliding.NewTimestampCounter(2), 2),
        sliding.NewElement(sliding.NewTimestampCounter(3), 3),
        sliding.NewElement(sliding.NewTimestampCounter(4), 4),
    }
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Overlapping windows: [1,3], [2,4]
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(sliding.NewTimestampCounter(1), sliding.NewTimestampCounter(3)),
        sliding.NewWindow(sliding.NewTimestampCounter(2), sliding.NewTimestampCounter(4)),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan int, 2)
    go sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, func(a, b int) int { return a + b }, 0, ws)

    expected := []int{1 + 2 + 3, 2 + 3 + 4}
    for i, exp := range expected {
        got := <-out
        if got != exp {
            t.Errorf("overlapping window %d: got %d, want %d", i, got, exp)
        }
    }
}

func TestAggregate_WallclockString(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(3*time.Minute)), "C"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(4*time.Minute)), "D"),
    }
    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Windows: [12:01, 12:02], [12:03, 12:04]
    windows := []sliding.Window[sliding.TimestampWallclock]{
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))),
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(3*time.Minute)), sliding.NewTimestampWallclock(base.Add(4*time.Minute))),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, 2)
    go sliding.Aggregate[sliding.TimestampWallclock, sliding.TimestampWallclock, string](in, out, func(a, b string) string { return a + b }, "", ws)

    expected := []string{"AB", "CD"}
    for i, exp := range expected {
        got := <-out
        if got != exp {
            t.Errorf("wallclock window %d: got %q, want %q", i, got, exp)
        }
    }
}

func TestAggregate_WallclockString_EmptyWindow(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
    }
    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Window after all elements
    windows := []sliding.Window[sliding.TimestampWallclock]{
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(11*time.Minute)), sliding.NewTimestampWallclock(base.Add(12*time.Minute))),
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, 1)
    go sliding.Aggregate[sliding.TimestampWallclock, sliding.TimestampWallclock, string](in, out, func(a, b string) string { return a + b }, "", ws)

    got := <-out
    if got != "" {
        t.Errorf("empty window: got %q, want \"\"", got)
    }
}

func TestAggregate_WallclockString_WindowDoesNotMove(t *testing.T) {
    base := time.Date(2024, 1, 1, 12, 0, 0, 0, time.UTC)
    elems := []sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string]{
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), "A"),
        sliding.NewElement(sliding.NewTimestampWallclock(base.Add(2*time.Minute)), "B"),
    }
    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, string], len(elems))
    for _, e := range elems {
        in <- e
    }
    close(in)

    // Same window repeated
    windows := []sliding.Window[sliding.TimestampWallclock]{
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))), // AB
        sliding.NewWindow(sliding.NewTimestampWallclock(base.Add(1*time.Minute)), sliding.NewTimestampWallclock(base.Add(2*time.Minute))), // AB
    }
    winIdx := 0
    ws := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    out := make(chan string, 2)
    go sliding.Aggregate[sliding.TimestampWallclock, sliding.TimestampWallclock, string](in, out, func(a, b string) string { return a + b }, "", ws)

    expected := []string{"AB", "AB"}
    for i, exp := range expected {
        got := <-out
        if got != exp {
            t.Errorf("window does not move %d: got %q, want %q", i, got, exp)
        }
    }
}

/*

import (
    "bytes"
    "fmt"
    "slices"
    "testing"
    "github.com/flxch/pipeline"
    "github.com/flxch/sliding"
)


var aggregationTestcases = []testcase{
    testcase{
        op:       func(s, t int) int { return s + t },
        elems:    []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 9},
        windows:  []sliding.Window{},
        expected: []int{},
    },
    testcase{
        op:       func(s, t int) int { return s + t },
        elems:    []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 9},
        windows:  []sliding.Window{sliding.Window{0,9}},
        expected: []int{45},
    },
    testcase{
        op:       func(s, t int) int { return s + t },
        elems:    []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 9},
        windows:  []sliding.Window{
            sliding.Window{0,0},
            sliding.Window{1,1},
            sliding.Window{2,2},
            sliding.Window{3,3}},
        expected: []int{0, 1, 2, 3},
    },
    testcase{
        op:       func(s, t int) int { return s + t },
        elems:    []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 9},
        windows:  []sliding.Window{
            sliding.Window{0,1},
            sliding.Window{4,6}},
        expected: []int{1, 15},
    },
    testcase{
        op:       func(s, t int) int { return s + t },
        elems:    []int{0, 1, 2, 3, 4, 5, 6, 7, 8, 9},
        windows:  []sliding.Window{
            sliding.Window{2,3},
            sliding.Window{2,3},
            sliding.Window{2,5},
            sliding.Window{9,9}},
        expected: []int{5, 5, 14, 9},
    },
}

func TestAggregate(t *testing.T) {
    for i, tc := range aggregationTestcases {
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

func TestAggregateAssoc_Random(t *testing.T) {
    count := 0
    tc := randomTestcase(func(s, t int) int { count++; return s + t }, nil, 10000, 5000, 100)
    res, err := runAggregateAssocTest(tc.op, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op applications: %d", count)
}

func TestAggregateAssoc_Fixed(t *testing.T) {
    count := 0
    tc := fixedTestcase(func(s, t int) int { count++; return s + t }, nil, 10000, 1000, 10)
    res, err := runAggregateAssocTest(tc.op, tc.elems, tc.windows)
    if err != nil {
        t.Errorf("%v", err)
    } else if !slices.Equal(res, tc.expected) {
        t.Errorf("expected %v, got %v", tc.expected, res)
    }
    t.Logf("number of op applications: %d", count)
}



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


// Auxiliary functions for running the tests.

func runAggregateTest[T any](op sliding.Op[T], elems []T, windows []sliding.Window) (res []T, err error) {
    in := make(chan T, 0)
    go func() {
        for _, s := range elems {
            in <- s
        }
        close(in)
    }()

    out := make(chan T, 0)
    wait := make(chan struct{}, 0)
    go func() {
        for s := range out {
            res = append(res, s)
        }
        close(wait)
    }()

    d := -1
    next := func() (sliding.Window, bool) {
        d++
        if d >= len(windows) {
            return sliding.Window{}, false
        }
        return windows[d], true
    }

    // Convert panic into error.
    defer func() {
        if r := recover(); r != nil {
            err = fmt.Errorf("panic: %v", r)
        }
    }()
    sliding.Aggregate(in, out, op, next)

    close(out)
    <-wait

    return res, err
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
