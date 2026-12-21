package stats_test

import (
    "fmt"
    "math"
    "math/big"
    "github.com/flxch/sliding"
    "github.com/flxch/sliding/stats"
)


type counter = sliding.TimestampCounter

// counterWindows returns a window generator for the inclusive windows
// [1,size], [2,size+1], ..., one per step, count windows in total.
func counterWindows(size, count uint64) func() (sliding.Window[counter], bool) {
    i := uint64(0)
    return func() (sliding.Window[counter], bool) {
        if i >= count {
            return sliding.Window[counter]{}, false
        }
        w := sliding.Window[counter]{
            Left:  sliding.NewTimestampCounter(i + 1),
            Right: sliding.NewTimestampCounter(i + size),
        }
        i++
        return w, true
    }
}


// This example computes mean, variance and standard deviation of float64
// values over a sliding window of four elements with AggregateInv.
func ExampleAggregateInv_stats() {
    type Elem = sliding.Element[counter, counter, stats.Agg[float64]]
    ops := stats.NewOps[float64](stats.Float64{})

    values := []float64{4, 8, 6, 2, 10, 12, 3, 9}
    in := make(chan Elem, len(values))
    for i, v := range values {
        in <- Elem{
            Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
            Data:      ops.Single(v),
        }
    }
    close(in)

    out := make(chan stats.Agg[float64])
    go func() {
        sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
            stats.Agg[float64]{}, counterWindows(4, 5))
        close(out)
    }()

    for a := range out {
        mean, ok := a.Mean()
        if !ok {
            fmt.Println("empty")
            continue
        }
        v, _ := ops.Variance(a)
        sd, _ := ops.StdDev(a, math.Sqrt)
        fmt.Printf("mean=%.2f var=%.2f sd=%.3f\n", mean, v, sd)
    }

    // Output:
    // mean=5.00 var=5.00 sd=2.236
    // mean=6.50 var=8.75 sd=2.958
    // mean=7.50 var=14.75 sd=3.841
    // mean=6.75 var=18.69 sd=4.323
    // mean=8.50 var=11.25 sd=3.354
}

// This example computes the same statistics exactly, as rational numbers,
// with AggregateAssoc, which needs only Combine.
func ExampleAggregateAssoc_statsRat() {
    type Elem = sliding.Element[counter, counter, stats.Agg[*big.Rat]]
    ops := stats.NewOps[*big.Rat](stats.BigRat{})

    values := []int64{4, 8, 6, 2, 10, 12, 3, 9}
    in := make(chan Elem, len(values))
    for i, v := range values {
        in <- Elem{
            Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
            Data:      ops.Single(big.NewRat(v, 1)),
        }
    }
    close(in)

    out := make(chan stats.Agg[*big.Rat])
    go func() {
        sliding.AggregateAssoc(in, out, ops.Combine,
            stats.Agg[*big.Rat]{}, counterWindows(4, 5))
        close(out)
    }()

    for a := range out {
        mean, ok := a.Mean()
        if !ok {
            fmt.Println("empty")
            continue
        }
        v, _ := ops.Variance(a)
        fmt.Println(mean.RatString(), v.RatString())
    }

    // Output:
    // 5 5
    // 13/2 35/4
    // 15/2 59/4
    // 27/4 299/16
    // 17/2 45/4
}
