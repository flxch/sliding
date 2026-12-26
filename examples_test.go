package sliding_test

import (
    "fmt"
    "time"
    "github.com/flxch/sliding"
)


func ExampleAggregate() {
    // Associative operation: string concatenation.
    op := func(s, t string) string { return s + t }

    // Simple integer (uint64) timestamps from 0 to 10 in slice.
    timestamps := make([]sliding.TimestampCounter, 11)
    for i := range timestamps {
        timestamps[i] = sliding.NewTimestampCounter(uint64(i))
    }

    // Timestamped stream elements as slice.
    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, string]{
        sliding.NewElement(timestamps[0], "Hello"), // 0
        sliding.NewElement(timestamps[1], ", "),    // 1
        sliding.NewElement(timestamps[2], "World"), // 2
        sliding.NewElement(timestamps[3], "!"),     // 3
        sliding.NewElement(timestamps[4], "skip"),  // 4
        sliding.NewElement(timestamps[5], "foo"),   // 5
        sliding.NewElement(timestamps[6], "goo"),   // 6
        sliding.NewElement(timestamps[7], "moo"),   // 7
        sliding.NewElement(timestamps[8], "hoo"),   // 8
        sliding.NewElement(timestamps[9], "bar"),   // 9
        sliding.NewElement(timestamps[10], "baz"),  // 10
    }

    // Windows for which the aggregations should be computed.
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(timestamps[0], timestamps[0]),   // "Hello"
        sliding.NewWindow(timestamps[0], timestamps[3]),   // "Hello", ", ", "World", "!"
        sliding.NewWindow(timestamps[2], timestamps[3]),   // "World", "!"
        sliding.NewWindow(timestamps[5], timestamps[6]),   // "foo", "goo"
        sliding.NewWindow(timestamps[5], timestamps[6]),   // "foo", "goo"
        sliding.NewWindow(timestamps[5], timestamps[7]),   // "foo", "goo", "moo"
        sliding.NewWindow(timestamps[6], timestamps[7]),   // "goo", "moo"
        sliding.NewWindow(timestamps[7], timestamps[8]),   // "moo", "hoo"
        sliding.NewWindow(timestamps[9], timestamps[10]),  // "bar", "baz"
        sliding.NewWindow(timestamps[10], timestamps[10]), // "baz"
    }

    // Create input channel and start goroutine that sends the steam elements.
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, string])
    go func() {
        for _, elem := range elems {
            in <- elem
        }
        close(in)
    }()

    // Create output channel and start goroutine that receives and prints
    // aggregated values.
    out := make(chan string)
    wait := make(chan struct{})
    go func() {
        for s := range out {
            fmt.Println(s)
        }
        close(wait)
    }()

    // Define a function that returns the next window.
    var d int
    next := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if d >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[d]
        d++
        return w, true
    }

    // Aggregate values for the windows.
    sliding.Aggregate(in, out, op, "", next)
    // Note: sliding.AggregateAssoc would be more efficient here in the sense
    // that it reuses applications of the operation op from previous windows.

    close(out)
    <-wait

    // Output:
    // Hello
    // Hello, World!
    // World!
    // foogoo
    // foogoo
    // foogoomoo
    // goomoo
    // moohoo
    // barbaz
    // baz
}

func ExampleAggregateAssoc() {
    // Associative operation: integer addition.
    op := func(n, m int) int { return n + m }

    // Use wallclock timestamps (time.Time) spaced by 1 second.
    base := time.Date(2024, 1, 1, 0, 0, 0, 0, time.UTC)
    timestamps := make([]sliding.TimestampWallclock, 5)
    for i := range timestamps {
        timestamps[i] = sliding.NewTimestampWallclock(base.Add(time.Duration(i) * time.Second))
    }

    // Send timestamped elements over the in channel.
    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, int])
    go func() {
        for i, v := range []int{10, 20, 30, 40, 50} {
            in <- sliding.NewElement(timestamps[i], v)
        }
        close(in)
    }()

    // Print values that are received over the out channel.
    out := make(chan int)
    wait := make(chan struct{})
    go func() {
        for v := range out {
            fmt.Println(v)
        }
        close(wait)
    }()

    // Define a function that returns the next window.
    windows := []sliding.Window[sliding.TimestampWallclock]{
        sliding.NewWindow(timestamps[0], timestamps[2]), // [10, 20, 30]
        sliding.NewWindow(timestamps[1], timestamps[3]), // [20, 30, 40]
        sliding.NewWindow(timestamps[2], timestamps[4]), // [30, 40, 50]
    }
    var d int
    next := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if d >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[d]
        d++
        return w, true
    }

    // Aggregate values for the windows.
    sliding.AggregateAssoc(in, out, op, 0, next)

    close(out)
    <-wait

    // Output:
    // 60
    // 90
    // 120
}

func ExampleAggregateInv() {
    // Associative operation (integer addition) and inverse operation (integer
    // subtraction).
    add := func(n, m int) int { return n + m }
    sub := func(n, m int) int { return n - m }

    // Use wallclock timestamps (time.Time) spaced by 1 second.
    base := time.Date(2024, 1, 1, 0, 0, 0, 0, time.UTC)
    timestamps := make([]sliding.TimestampWallclock, 5)
    for i := range timestamps {
        timestamps[i] = sliding.NewTimestampWallclock(base.Add(time.Duration(i) * time.Second))
    }

    // Send timestamped elements over the in channel.
    in := make(chan sliding.Element[sliding.TimestampWallclock, sliding.TimestampWallclock, int])
    go func() {
        for i, v := range []int{10, 20, 30, 40, 50} {
            in <- sliding.NewElement(timestamps[i], v)
        }
        close(in)
    }()

    // Print values that are received over the out channel.
    out := make(chan int)
    wait := make(chan struct{})
    go func() {
        for v := range out {
            fmt.Println(v)
        }
        close(wait)
    }()

    // Define a function that returns the next window.
    windows := []sliding.Window[sliding.TimestampWallclock]{
        sliding.NewWindow(timestamps[0], timestamps[2]), // [10, 20, 30]
        sliding.NewWindow(timestamps[1], timestamps[3]), // [20, 30, 40]
        sliding.NewWindow(timestamps[2], timestamps[4]), // [30, 40, 50]
    }
    var d int
    next := func() (sliding.Window[sliding.TimestampWallclock], bool) {
        if d >= len(windows) {
            return sliding.Window[sliding.TimestampWallclock]{}, false
        }
        w := windows[d]
        d++
        return w, true
    }

    // Aggregate values for the windows.
    sliding.AggregateInv(in, out, add, sub, 0, next)

    close(out)
    <-wait

    // Output:
    // 60
    // 90
    // 120
}

func ExampleAggregateFoldl() {
    // Left-folding operation: prepend prefix string to integer elements, returning string.
    op := func(acc string, n int) string {
        return fmt.Sprintf("%s%d", acc, n)
    }

    timestamps := make([]sliding.TimestampCounter, 4)
    for i := range timestamps {
        timestamps[i] = sliding.NewTimestampCounter(uint64(i))
    }

    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(timestamps[0], 1),
        sliding.NewElement(timestamps[1], 2),
        sliding.NewElement(timestamps[2], 3),
        sliding.NewElement(timestamps[3], 4),
    }

    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(timestamps[0], timestamps[2]), // elements: 1, 2, 3
        sliding.NewWindow(timestamps[1], timestamps[3]), // elements: 2, 3, 4
    }

    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int])
    go func() {
        for _, elem := range elems {
            in <- elem
        }
        close(in)
    }()

    out := make(chan string)
    wait := make(chan struct{})
    go func() {
        for s := range out {
            fmt.Println(s)
        }
        close(wait)
    }()

    var d int
    next := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if d >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[d]
        d++
        return w, true
    }

    sliding.AggregateFoldl(in, out, op, "start:", next)

    close(out)
    <-wait

    // Output:
    // start:123
    // start:234
}

func ExampleAggregateFoldr() {
    // Right-folding operation: combine integer element with accumulator string.
    op := func(n int, acc string) string {
        return fmt.Sprintf("%d-%s", n, acc)
    }

    timestamps := make([]sliding.TimestampCounter, 4)
    for i := range timestamps {
        timestamps[i] = sliding.NewTimestampCounter(uint64(i))
    }

    elems := []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]{
        sliding.NewElement(timestamps[0], 1),
        sliding.NewElement(timestamps[1], 2),
        sliding.NewElement(timestamps[2], 3),
        sliding.NewElement(timestamps[3], 4),
    }

    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(timestamps[0], timestamps[2]), // elements: 1, 2, 3
        sliding.NewWindow(timestamps[1], timestamps[3]), // elements: 2, 3, 4
    }

    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int])
    go func() {
        for _, elem := range elems {
            in <- elem
        }
        close(in)
    }()

    out := make(chan string)
    wait := make(chan struct{})
    go func() {
        for s := range out {
            fmt.Println(s)
        }
        close(wait)
    }()

    var d int
    next := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if d >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[d]
        d++
        return w, true
    }

    sliding.AggregateFoldr(in, out, op, "end", next)

    close(out)
    <-wait

    // Output:
    // 1-2-3-end
    // 2-3-4-end
}


// This example drives a push-based Aggregator by hand: it pushes elements,
// announces a watermark, and ends the input.  The window generator is
// unbounded; the windows are [1,3], [4,6], [7,9], ... of three time units.
// The aggregator calls emit for every window that becomes complete, in window
// order, while the caller keeps control of the loop.
func ExampleAggregator() {
    type counter = sliding.TimestampCounter
    ts := sliding.NewTimestampCounter

    // Tumbling windows [1,3], [4,6], [7,9], ... without end.
    left := uint64(1)
    windows := func() (sliding.Window[counter], bool) {
        w := sliding.NewWindow(ts(left), ts(left+2))
        left += 3
        return w, true
    }

    sum := func(a, b int) int { return a + b }
    agg := sliding.NewAggregator[counter, counter](sum, 0, windows)

    // emit receives every complete window and its value.  Empty reports
    // whether the window has no element, so that the value is the neutral
    // element 0.
    emit := func(w sliding.Window[counter], v int) {
        note := ""
        if agg.Empty() {
            note = " (empty)"
        }
        fmt.Printf("[%d,%d] %d%s\n", w.Left.ToInt(), w.Right.ToInt(), v, note)
    }

    push := func(t uint64, v int) {
        fmt.Printf("push %d\n", t)
        agg.Push(sliding.NewElement(ts(t), v), emit)
    }

    push(1, 10)
    push(2, 20)
    push(3, 30)
    push(5, 50) // an element after [1,3] completes it
    push(6, 60)

    // A watermark says that no element with a smaller timestamp follows.  It
    // completes [4,6] although no element after that window has arrived.
    fmt.Println("watermark 8")
    agg.Advance(ts(8), emit)

    push(13, 130) // completes [7,9] and the empty window [10,12]

    // The end of the input emits the windows that begin at or before the latest
    // timestamp (13) and drops the others.  [13,15] is only partly covered.
    fmt.Println("close")
    agg.Close(emit)

    // Output:
    // push 1
    // push 2
    // push 3
    // push 5
    // [1,3] 60
    // push 6
    // watermark 8
    // [4,6] 110
    // push 13
    // [7,9] 0 (empty)
    // [10,12] 0 (empty)
    // close
    // [13,15] 130
}
