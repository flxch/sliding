# stage

Package `github.com/flxch/sliding/stage` runs the sliding window aggregations
of [`sliding`](..) as stages of a [`pipeline`](https://github.com/flxch/pipeline).
It takes a stream of timestamped elements, aggregates them over windows, and
outputs one result per window, so windowed statistics become one more stage
between a source and a sink.

```
go get github.com/flxch/sliding
```

Requires Go 1.27 (the `pipeline` package uses generic methods) and a version of
`pipeline` with the raw-channel `AddProcess` and `Merge` options.

## Example

The program below computes the mean and standard deviation of temperature
readings over windows of three seconds that move by one second.  It combines
the stage with the `stats` subpackage and uses `AggregateInv`, which updates
each window incrementally from the previous one.

```go
package main

import (
	"context"
	"fmt"
	"log"
	"math"

	"github.com/flxch/pipeline"
	"github.com/flxch/sliding"
	"github.com/flxch/sliding/stage"
	"github.com/flxch/sliding/stats"
)

type Reading struct {
	Sec  uint64  // Unix time in seconds
	Temp float64 // temperature
}

func main() {
	readings := []Reading{
		{100, 20}, {101, 22}, {102, 21}, {103, 23}, {104, 25}, {105, 24},
	}

	p := pipeline.New()

	// Source: the sensor readings (finite here, but could be endless).
	src := p.AddSource("sensor", func(_ context.Context, emit func(Reading) error) error {
		for _, r := range readings {
			if err := emit(r); err != nil {
				return err
			}
		}
		return nil
	})

	// Stamp: give every reading its timestamp and the data item to aggregate.
	// stats.Agg carries count, mean, and variance information, and ops.Combine
	// and ops.Remove are the operator and its inverse for AggregateInv.
	ops := stats.NewOps[float64](stats.Float64{})
	stamped := stage.Stamp(p, "stamp", src, func(r Reading) (sliding.TimestampUnix, stats.Agg[float64]) {
		return sliding.NewTimestampUnix(r.Sec, 0), ops.Single(r.Temp)
	})

	// Windows of three seconds that move by one second, without end.
	sec := uint64(100)
	windows := func() (sliding.Window[sliding.TimestampUnix], bool) {
		w := sliding.Window[sliding.TimestampUnix]{
			Left:  sliding.NewTimestampUnix(sec, 0),
			Right: sliding.NewTimestampUnix(sec+2, 0),
		}
		sec++
		return w, true
	}

	// Aggregation stage: one stats.Agg per window.
	aggs := stage.AggregateInv(p, "stats", stamped, ops.Combine, ops.Remove, stats.Agg[float64]{}, windows)

	// Sink: print the window and its mean and standard deviation.
	type Result = stage.Result[sliding.TimestampUnix, stats.Agg[float64]]
	p.AddSink("print", aggs, func(_ context.Context, r Result) error {
		mean, _ := r.Value.Mean()
		sd, _ := ops.StdDev(r.Value, math.Sqrt)
		fmt.Printf("[%d,%d] n=%d mean=%.2f sd=%.2f\n",
			r.Window.Left.Integral(), r.Window.Right.Integral(), r.Value.N, mean, sd)
		return nil
	})

	if err := p.Start(context.Background()); err != nil {
		log.Fatal(err)
	}
	if err := p.Wait(); err != nil {
		log.Fatal(err)
	}
}
```

Output:

```
[100,102] n=3 mean=21.00 sd=0.82
[101,103] n=3 mean=22.00 sd=0.82
[102,104] n=3 mean=23.00 sd=1.63
[103,105] n=3 mean=24.00 sd=0.82
[104,106] n=2 mean=24.50 sd=0.50
[105,107] n=1 mean=24.00 sd=0.00
```

The window generator never ends, yet the pipeline terminates: after the input
has ended, the stage stops at the first window that lies after the last
reading.  The last two windows are partial (see [Semantics](#semantics)).

## API

| Function | Wraps | Use when |
|---|---|---|
| `Stamp(p, name, in, f)` | | Turn items into timestamped elements; `f` returns the timestamp and the data item |
| `Aggregate(p, name, in, op, z, ws)` | `sliding.Aggregate` | Any binary operator |
| `AggregateAssoc(p, name, in, op, z, ws)` | `sliding.AggregateAssoc` | `op` is associative; reuses partial results across overlapping windows |
| `AggregateInv(p, name, in, op, inv, z, ws)` | `sliding.AggregateInv` | `op` has an inverse `inv`; updates incrementally |
| `AggregateFoldl(p, name, in, op, z, ws)` | `sliding.AggregateFoldl` | Fold from the left; the result type may differ from the element type |
| `AggregateFoldr(p, name, in, op, z, ws)` | `sliding.AggregateFoldr` | Fold from the right |

All `Aggregate...` functions take a `pipeline.Stream[sliding.Element[TS, T, D]]`
and return a `pipeline.Stream[stage.Result[T, R]]`, where

```go
type Result[T, D any] struct {
	Window sliding.Window[T] // the window that was aggregated
	Value  D                 // the aggregated value, or z if the window is empty
}
```

They take `stage.Option`s (see [Options](#options)); pipeline options such as
`WithBufferSize` and `WithLogger` are passed with `stage.Pipeline(...)`.  The operators `op`, `inv`, the neutral element `z`, and the
window generator `ws` have the same meaning as in `sliding`; see its
documentation for the requirements on them.  The functions are package-level
because Go does not allow adding methods to `pipeline.Pipeline` from another
package.

Elements can also come from a stage that already produces
`sliding.Element` values; `Stamp` is only a convenience for the common case.

## Options

| Option | Meaning |
|---|---|
| `Pipeline(opts...)` | Pass `pipeline.Option`s (buffer size, logger, error policy, ...) to the underlying stage |
| `WithMarks(isMark)` | Elements whose data `isMark` recognizes are watermarks; they are not aggregated |
| `WithPunctuation(f)` | `f` derives a watermark from an element |
| `WithHeartbeat(interval, now)` | Every `interval`, `now()` is a watermark; closes windows without input |
| `WithLatePolicy(p)` | What to do with an element earlier than the progress: `LateDrop` (default), `LateLog`, `LateFail`, `LateIgnore` |
| `WithOnLate(fn)` | Hook for every late element |
| `WithSkipEmpty()` | Output nothing for windows without elements |

Options that depend on the element types are checked when the stage is added;
a mismatch makes `Start` return an error that wraps `pipeline.ErrOptionType`.

`MergeMin(p, name, ins, isMark, mark)` merges several element streams so that
the merged watermark is the minimum of the inputs' latest watermarks.

## Semantics

**Input order.**  As in `sliding`, the elements must arrive in timestamp order,
and the windows must move to the right.  The window generator is called from
the stage's own goroutine only, so it may keep state without locks.  The
pipeline does not order elements: after a `Merge`, the pipeline designer
restores the order, for example with an `AddProcess` stage that holds elements
back until a watermark has passed them (the test `TestMergeMinReorderAggregate`
shows one).

**Progress and late elements.**  The stage tracks the progress: the timestamp
of the latest element or watermark.  An element earlier than the progress is
late, and the late policy decides what happens (default: drop).  Equal
timestamps are not late.

**Watermarks.**  A watermark with timestamp W means "no element with a
timestamp earlier than W follows".  It completes every window whose right bound
is before W (the same test as for an element).  The pipeline designer chooses
the data type, for example

```go
type Msg struct {
	Mark bool
	V    float64
}
```

and `WithMarks(func(m Msg) bool { return m.Mark })`.  Stages in between must
forward marks (user code in `AddMap` and `AddFilter` sees them), and the default
error policy `SkipItem` would silently drop a mark whose stage function failed,
so use `FailFast` there.  `Tee` copies marks; `Merge` needs `MergeMin`.  A
watermark that is not later than the progress is outdated and ignored.
The stage's results carry no watermarks.

**When a window is output.**  A window is output when an element after it has
arrived, when a watermark has passed it, or when the input has ended.  Without
watermarks, a quiet stream delays the last window until the next element or the
end of the input.  `WithHeartbeat` closes windows by the clock.  Heartbeat and
watermark timestamps must stay behind the timestamps of elements still to come,
because such elements are late afterwards; subtract a lag in `now`.

**End of input.**  The input ends when all sources have finished or `Stop` was
called.  The stage then outputs the remaining windows that begin at or before
the progress; the final windows may be partial.  Windows after the progress are
not output, even if the window generator would return more, so an unbounded
generator is fine.  Windows without elements before that point yield the
neutral element `z` (or nothing with `WithSkipEmpty`).  An empty input yields no
results.  After a long gap, a watermark far ahead of the last window makes the
stage output one result per skipped window.

**Windows ending early.**  If the window generator ends before the input, the
stage outputs no more results and discards the rest of the input, so upstream
stages never block.  The stage finishes when the input ends.

**Abort.**  If the pipeline is aborted (context cancelled, `Abort`, a
`FailFast` error, an expired `Shutdown` deadline), the stage stops without
finishing the current window.  A `Stop` is not an abort: the stage drains and
outputs its results.

**Errors.**  A panic in an operator is recovered and ends the stage like an
error: the rest of the input is discarded, the output closes, and
`Pipeline.Wait` returns a `*pipeline.StageError` that wraps a
`*pipeline.PanicError`.  A late element with `LateFail` ends the stage with
`stage.ErrLate`.

## How it works

Each stage is one `pipeline.AddProcess` goroutine that drives a push-based
`sliding.Aggregator`: it pushes every element, announces watermarks with
`Advance`, and calls `Close` when the input ends.  The aggregator emits a
result for every window that becomes complete.  There are no helper goroutines
and no private channels, and the loop waits for the input and the heartbeat
timer in one `select` (with a non-blocking receive first).

## Testing

```
go test -race ./...
```

The tests compare every stage with the corresponding `sliding` function on the
same input, and cover unbounded windows, gaps, graceful stop, abort, operator
panics, watermarks, heartbeats, late policies, option type errors, and a merge
of marked streams with a hand-written reordering stage.
