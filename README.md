# Sliding Window Algorithms in Go

`sliding` is a Go package that provides efficient algorithms for
computing stream aggregations over sliding windows. It supports
generic timestamps, arbitrary reduction operators, and specialized
optimizations for associative and invertible operators.

## Features

- **Generic Timestamps**: Decouple windowing logic from concrete time
  representations. Out-of-the-box support for:
  - Counter-based logical timestamps (`TimestampCounter`)
  - Wallclock time (`TimestampWallclock`)
  - Unix timestamps (`TimestampUnix`)
  - Custom user-defined timeline implementations.
- **Aggregation & Folding Paradigms**:
  1. **General Aggregation (`Aggregate`)**: Simple, robust aggregation
     over arbitrary binary operators.
  2. **Associative Aggregation (`AggregateAssoc`)**: High-performance
     tree-caching algorithm tailored for associative operators.
  3. **Invertible Aggregation (`AggregateInv`)**: Incremental
     evaluation using both an operator and its inverse (`op` and
     `inv`) to minimize computational overhead.
  4. **Folding Aggregations (`AggregateFoldl` & `AggregateFoldr`)**:
     Window folding over left (`AggregateFoldl`) and right
     (`AggregateFoldr`) accumulators.
- **Concurrency-Safe**: Streams and window generators communicate
  seamlessly over Go channels.

---

## Installation

```bash
go get github.com/flxch/sliding
```

---

## Usage Example (`Aggregate`)

```go
package main

import (
    "fmt"
    "github.com/flxch/sliding"
)

func main() {
    // Associative string concatenation operation
    op := func(s, t string) string { return s + t }

    // Input stream channel
    in := make(chan sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, string])
    go func() {
        in <- sliding.NewElement(sliding.NewTimestampCounter(0), "Hello")
        in <- sliding.NewElement(sliding.NewTimestampCounter(1), " ")
        in <- sliding.NewElement(sliding.NewTimestampCounter(2), "World!")
        close(in)
    }()

    // Output channel and wait synchronization
    out := make(chan string)
    wait := make(chan struct{})
    go func() {
        for res := range out {
            fmt.Println(res)
        }
        close(wait)
    }()

    // Window generator: window [0, 2]
    windows := []sliding.Window[sliding.TimestampCounter]{
        sliding.NewWindow(sliding.NewTimestampCounter(0), sliding.NewTimestampCounter(2)),
    }
    winIdx := 0
    nextWindow := func() (sliding.Window[sliding.TimestampCounter], bool) {
        if winIdx >= len(windows) {
            return sliding.Window[sliding.TimestampCounter]{}, false
        }
        w := windows[winIdx]
        winIdx++
        return w, true
    }

    sliding.Aggregate(in, out, op, "", nextWindow)
    close(out)
    <-wait
}
```

---

## License

BSD License. See [LICENSE](LICENSE) for details.
