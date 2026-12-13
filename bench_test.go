package sliding_test

import (
    "fmt"
    "math/rand/v2"
    "testing"
    "github.com/flxch/sliding"
)


// Benchmark parameters.

const (
    streamlen = 10000 // stream length
    winsize   = 1000  // approximate window size
    winshift  = 10    // window shift in each step
    chsize    = 10    // channel size (in and out)
    delay     = 10    // delay for aggregation operators
)

var (
    // Number of windows (equals the number of aggregated values).
    winnums  []int = []int{100, 200, 400, 800}
    // Window sizes.
    winsizes []int = []int{100, 200, 400, 800}
)

// A function that keeps the CPU busy for some time.  Used in delay the
// aggregation operators op and inv.
func fib(n int) int {
    if n == 0 {
        return 0
    }
    if n == 1 {
        return 1
    }
    return fib(n - 1) + fib(n - 2)
}


// Measure the time for a single operation that is used in the aggregation
// benchmarks below.

var f int
func BenchmarkOp(b *testing.B) {
    b.StopTimer()
    b.ReportAllocs()
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    for i := 0; i < b.N; i++ {
        x, y := int(rand.Int32()), int(rand.Int32())
        b.StartTimer()
        f = op(x, y)
        b.StopTimer()
    }
}

func BenchmarkInv(b *testing.B) {
    b.StopTimer()
    b.ReportAllocs()
    inv := func(x, y int) int { f = fib(rand.IntN(delay)); return x - y }
    for i := 0; i < b.N; i++ {
        x, y := int(rand.Int32()), int(rand.Int32())
        b.StartTimer()
        f = inv(x, y)
        b.StopTimer()
    }
}


// Measure the time for computing of aggregating stream elements over a sliding
// window.

type aggregFn func(<-chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], chan<- int, sliding.Op[int], sliding.Op[int], int, sliding.Next[sliding.TimestampCounter])


func BenchmarkAggregate_Fixed(b *testing.B) {
    b.Logf("stream length: %d, winshift: %d", streamlen, winshift)
    wrap := func(in <-chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], out chan<- int, op, _ sliding.Op[int], z int, next sliding.Next[sliding.TimestampCounter]) {
        sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, op, z, next)
    }
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    for _, winsize := range winsizes {
        b.Run(fmt.Sprintf("|win|=%d", winsize), func(b *testing.B) {
            b.StopTimer()
            b.ReportAllocs()
            for i := 0; i < b.N; i++ {
                run(b, fixedBenchmark(op, nil, streamlen, winsize, winshift), wrap)
            }
        })
    }
}

func BenchmarkAggregateAssoc_Fixed(b *testing.B) {
    b.Logf("stream length: %d, winshift: %d", streamlen, winshift)
    wrap := func(in <-chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], out chan<- int, op, _ sliding.Op[int], z int, next sliding.Next[sliding.TimestampCounter]) {
        sliding.AggregateAssoc(in, out, op, z, next)
    }
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    for _, winsize := range winsizes {
        b.Run(fmt.Sprintf("|win|=%d", winsize), func(b *testing.B) {
            b.StopTimer()
            b.ReportAllocs()
            for i := 0; i < b.N; i++ {
                run(b, fixedBenchmark(op, nil, streamlen, winsize, winshift), wrap)
            }
        })
    }
}


func BenchmarkAggregate_Random(b *testing.B) {
    b.Logf("stream length: %d, window size: %d", streamlen, winsize)
    wrap := func(in <-chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], out chan<- int, op, _ sliding.Op[int], z int, next sliding.Next[sliding.TimestampCounter]) {
        sliding.Aggregate[sliding.TimestampCounter, sliding.TimestampCounter, int](in, out, op, z, next)
    }
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    for _, winnum := range winnums {
        b.Run(fmt.Sprintf("#win=%d", winnum), func(b *testing.B) {
            b.StopTimer()
            b.ReportAllocs()
            for i := 0; i < b.N; i++ {
                run(b, randomBenchmark(op, nil, streamlen, winnum, winsize), wrap)
            }
        })
    }
}

func BenchmarkAggregateAssoc_Random(b *testing.B) {
    b.Logf("stream length: %d, window size: %d", streamlen, winsize)
    wrap := func(in <-chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], out chan<- int, op, _ sliding.Op[int], z int, next sliding.Next[sliding.TimestampCounter]) {
        sliding.AggregateAssoc(in, out, op, z, next)
    }
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    for _, winnum := range winnums {
        b.Run(fmt.Sprintf("#win=%d", winnum), func(b *testing.B) {
            b.StopTimer()
            b.ReportAllocs()
            for i := 0; i < b.N; i++ {
                run(b, randomBenchmark(op, nil, streamlen, winnum, winsize), wrap)
            }
        })
    }
}

func BenchmarkAggregateInv_Random(b *testing.B) {
    b.Logf("stream length: %d, window size: %d", streamlen, winsize)
    op := func(x, y int) int { f = fib(rand.IntN(delay)); return x + y }
    inv := func(x, y int) int { f = fib(rand.IntN(delay)); return x - y }
    for _, winnum := range winnums {
        b.Run(fmt.Sprintf("#win=%d", winnum), func(b *testing.B) {
            b.StopTimer()
            b.ReportAllocs()
            for i := 0; i < b.N; i++ {
                run(b, randomBenchmark(op, inv, streamlen, winnum, winsize), sliding.AggregateInv)
            }
        })
    }
}


var global int
func run(b *testing.B, tc testcase, aggregate aggregFn) {
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], chsize)
    go func() {
        for _, s := range tc.elems {
            in <- s
        }
        close(in)
    }()

    out := make(chan int, chsize)
    wait := make(chan struct{}, 0)
    go func() {
        for s := range out {
            global = s
        }
        close(wait)
    }()

    var d int
    next := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if d >= len(tc.windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        defer func() { d++ }()
        return tc.windows[d], true
    }

    // Convert panic into error.
    defer func() {
        if r := recover(); r != nil {
            b.Errorf("panic: %v", r)
        }
    }()

    b.StartTimer()
    aggregate(in, out, tc.op, tc.inv, 0, next)
    b.StopTimer()

    close(out)
    <-wait
}

