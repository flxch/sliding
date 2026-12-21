package median_test

import (
    "fmt"
    "math/big"
    "github.com/flxch/sliding"
    "github.com/flxch/sliding/median"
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


// Exact median of rational numbers, averaging the middle pair of even-sized
// windows.
func ExampleAggregateInv_medianRat() {
    type Elem = sliding.Element[counter, counter, median.Agg[*big.Rat]]

    values := []int64{5, 2, 8, 1, 9, 3, 7, 4}
    in := make(chan Elem, len(values))
    for i, v := range values {
        in <- Elem{
            Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
            Data:      median.Single(big.NewRat(v, 1)),
        }
    }
    close(in)

    ops := median.NewOps[*big.Rat](median.BigRat{}, median.BigRatMid)

    out := make(chan median.Agg[*big.Rat])
    go func() {
        sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
            median.Agg[*big.Rat]{}, counterWindows(4, 5))
        close(out)
    }()

    for a := range out {
        if a.N == 0 {
            fmt.Println("empty")
            continue
        }
        fmt.Println(a.Median.RatString())
    }

    // Output:
    // 7/2
    // 5
    // 11/2
    // 5
    // 11/2
}
