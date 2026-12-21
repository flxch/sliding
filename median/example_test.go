package median_test

import (
    "fmt"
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

// This example computes the median of floating-point values over a sliding
// window of three elements, advancing by one element each time.
func ExampleAggregateInv_median() {
    type Elem = sliding.Element[counter, counter, median.Agg[float64]]

    // The stream: one value per counter tick, timestamps 1 to 8.
    values := []float64{5, 2, 8, 1, 9, 3, 7, 4}
    in := make(chan Elem, len(values))
    for i, v := range values {
        in <- Elem{
            Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
            Data:      median.Single(v), // lift each item to a summary
        }
    }
    close(in)

    // For even-sized windows, take the average of the two middle elements.
    // (With windows of three elements, mid is never needed here.)
    ops := median.NewOps(func(lo, hi float64) float64 { return lo + (hi-lo)/2 })

    // AggregateInv does not close out, so close it when it returns.
    out := make(chan median.Agg[float64])
    go func() {
        sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
            median.Agg[float64]{}, counterWindows(3, 6))
        close(out)
    }()

    for a := range out {
        if a.N == 0 {
            fmt.Println("empty")
            continue
        }
        fmt.Println(a.Median)
    }

    // Output:
    // 5
    // 2
    // 8
    // 3
    // 7
    // 4
}

// This example computes the median of strings over a sliding window of four
// elements. Because the windows have an even size, the lower of the two
// middle strings is chosen.
func ExampleAggregateInv_medianStrings() {
    type Elem = sliding.Element[counter, counter, median.Agg[string]]

    words := []string{"pear", "apple", "fig", "kiwi", "banana", "plum", "mango", "grape"}
    in := make(chan Elem, len(words))
    for i, w := range words {
        in <- Elem{
            Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
            Data:      median.Single(w),
        }
    }
    close(in)

    // Strings cannot be averaged, so pick the lower middle element.
    ops := median.NewOps(median.Lower[string])

    out := make(chan median.Agg[string])
    go func() {
        sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
            median.Agg[string]{}, counterWindows(4, 5))
        close(out)
    }()

    for a := range out {
        if a.N == 0 {
            fmt.Println("empty")
            continue
        }
        fmt.Println(a.Median)
    }

    // Output:
    // fig
    // banana
    // fig
    // kiwi
    // grape
}
