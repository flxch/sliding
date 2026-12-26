# sliding

Package `github.com/flxch/sliding` computes **aggregations over sliding windows
of a timestamped stream**.  It provides several algorithms, from a simple
general one to ones that exploit properties of the operator (associativity, an
inverse), and works with any notion of time through generic timestamps.  Each
algorithm comes in two forms: a blocking function on Go channels, and a
push-based `Aggregator` that the caller drives, which supports watermarks and
needs no goroutines.

```
go get github.com/flxch/sliding
```

Requires Go 1.27.

## Concepts

A stream is a sequence of **elements**, each with a **timestamp** and a data
item.  A **window** is a closed interval `[Left, Right]` of timestamps; both
bounds belong to the window.  For every window that a **window generator**
returns, an algorithm outputs the aggregation of the data items of the elements
whose timestamps lie in the window.

| Type | Meaning |
|---|---|
| `Timestamp[T]` | Interface of timestamps: `Before(Window[T]) bool`, `After(Window[T]) bool`, and `Value() T` (identity; needed because of Go's type system) |
| `Compare(a, b)` | Orders two timestamps (negative, zero, positive); built on `Before` and `After`, so it works for every timestamp type |
| `Window[T]` | A window with the bounds `Left` and `Right` |
| `Element[TS, T, D]` | A stream element: `Timestamp TS` and `Data D` |
| `NextWindow[T]` | The window generator, `func() (Window[T], bool)`; `false` means there are no more windows |
| `Op[D]` | A binary operator `func(D, D) D` |
| `NewWindow(left, right)` | Creates a window; panics if `left` is after `right` |
| `NewElement(ts, d)` | Creates an element |

Requirements on the input, which the algorithms rely on:

- The elements arrive **ordered by timestamp**.  The algorithms do not check
  this: an element that arrives out of order is misplaced or ignored.  The
  `stage` subpackage detects such late elements.
- The windows **move to the right**: neither the left nor the right bound
  decreases from one window to the next, and each window is non-empty
  (`Left <= Right`).  Windows may overlap, and gaps between windows are fine.

## Algorithms

All algorithms have the same shape.  They read elements from `in`, write one
result per window to `out`, and **block** until the window generator `ws` is
exhausted, so run them in a goroutine (or in a pipeline, see below).  They do
**not** close `out`; the caller does that.  If a window contains no element, the
result is the neutral element `z`.

| Function | Operator | Idea |
|---|---|---|
| `Aggregate(in, out, op, z, ws)` | any `op` | Buffers the elements of the current window and aggregates them for each window.  General and robust, also for non-associative operators. |
| `AggregateAssoc(in, out, op, z, ws)` | associative `op` | Keeps a binary tree of partial aggregations and reuses them across overlapping windows. |
| `AggregateInv(in, out, op, inv, z, ws)` | `op` with an inverse `inv` | Updates the previous result by applying `inv` to the elements that leave the window and `op` to those that enter it, or recomputes the window if that takes fewer operations. |
| `AggregateFoldl(in, out, op, z, ws)` | `func(R, D) R` | Left fold with initial value `z`; the result type `R` may differ from the element type `D`. |
| `AggregateFoldr(in, out, op, z, ws)` | `func(D, R) R` | Right fold with initial value `z`. |

The generic parameters are `[TS Timestamp[T], T, D any]` (plus `R` for the
folds).  Type inference determines them from the channel and the window
generator.

Choosing an algorithm:

- Use `Aggregate` when the operator has no useful structure.
- Use `AggregateAssoc` when `op` is associative (sums, products, minima,
  concatenation, merging of summaries).
- Use `AggregateInv` when `op` has an inverse (sums, counts, and summaries such
  as those of the `stats` and `median` subpackages).  When consecutive
  windows overlap a lot, it can avoid recomputing each window.
- Use the folds when the result type differs from the element type, or when
  the order of the elements matters and the operator is not a plain binary
  operator on `D`.  The folds start from `z` (`Aggregate` starts from the first
  element, and uses `z` only for empty windows).

A window is **complete** as soon as an element after it has arrived (its
timestamp is after the window's right bound).  All five algorithms use this
rule.  (Before, `AggregateInv` used "an element at or after the right bound",
which could miss further elements with the same timestamp as the bound.)

The repository contains benchmarks that compare them (`go test -bench .`).

## Push-based aggregators

The channel functions block, so they cannot react to anything but the next
element.  An `Aggregator` is the same algorithm as a state object that the
caller drives.  It has no goroutines and no channels, so the caller can wait for
elements, timers, and watermarks in one loop.

| Constructor | Same algorithm as |
|---|---|
| `NewAggregator(op, z, ws)` | `Aggregate` |
| `NewAggregatorAssoc(op, z, ws)` | `AggregateAssoc` |
| `NewAggregatorInv(op, inv, z, ws)` | `AggregateInv` |
| `NewAggregatorFoldl(op, z, ws)` | `AggregateFoldl` |
| `NewAggregatorFoldr(op, z, ws)` | `AggregateFoldr` |

```go
agg := sliding.NewAggregator[counter, counter](sum, 0, windows)
emit := func(w sliding.Window[counter], v int) { fmt.Println(w, v) }

agg.Push(element, emit)    // an element; emit is called for each window it completes
agg.Advance(watermark, emit) // a watermark: no earlier element follows; completes windows
agg.Close(emit)            // the input ends
```

- `Push(e, emit)` adds an element.  `emit` is called with the window and its
  value for every window that `e` completes, in window order.
- `Advance(ts, emit)` announces a **watermark**: no element with a timestamp
  earlier than `ts` follows.  A window is complete when the watermark is after
  its right bound, the same test as for an element.  A watermark that is not later
  than the progress so far is ignored.
- `Close(emit)` ends the input.  It emits the windows that begin at or before the
  **progress** (the latest element timestamp or watermark) and drops the rest,
  so an unbounded window generator is fine.  The last windows may be partial.
  Without any element or watermark, nothing is emitted.  After `Close`, the
  aggregator does nothing.
- `Empty()` tells inside `emit` whether the window had no element, `Progress()`
  returns the progress, and `Buffered()` the number of held elements.

Differences from the channel functions: the channel functions keep emitting
windows after the input is closed until the window generator ends (which never
happens for an unbounded generator), whereas `Close` stops at the progress.
The elements must still be pushed in timestamp order.  An `Aggregator` is not
safe for concurrent use.  The tests compare every aggregator with its channel
function on random input.  `ExampleAggregator` shows a complete use.

## Example

The program below aggregates a stream with gaps in its timestamps (1, 2, 3, 6,
7, and 14) over five windows of four time units that move by two.  Windows are
defined over time, not over element counts, so they hold different numbers of
elements; the last window `[9,12]` is empty and yields `z`.  Note that every
aggregation needs its own input channel and window generator, since both are
consumed.

```go
package main

import (
	"fmt"
	"strconv"

	"github.com/flxch/sliding"
)

type counter = sliding.TimestampCounter

// element builds a stream element with a counter timestamp.
func element[D any](ts uint64, d D) sliding.Element[counter, counter, D] {
	return sliding.NewElement(sliding.NewTimestampCounter(ts), d)
}

// stream returns a closed channel that holds the elements.
func stream[D any](elems ...sliding.Element[counter, counter, D]) <-chan sliding.Element[counter, counter, D] {
	in := make(chan sliding.Element[counter, counter, D], len(elems))
	for _, e := range elems {
		in <- e
	}
	close(in)
	return in
}

// windows generates count windows [left, left+size-1], [left+step, ...], ...
func windows(left, size, step uint64, count int) sliding.NextWindow[counter] {
	i := 0
	return func() (sliding.Window[counter], bool) {
		if i >= count {
			return sliding.Window[counter]{}, false
		}
		l := left + uint64(i)*step
		i++
		return sliding.NewWindow(sliding.NewTimestampCounter(l), sliding.NewTimestampCounter(l+size-1)), true
	}
}

// collect runs an aggregation in a goroutine and returns all its results.  The
// aggregation functions do not close the output channel; the caller does.
func collect[R any](aggregate func(out chan<- R)) []R {
	out := make(chan R)
	go func() {
		aggregate(out)
		close(out)
	}()
	var results []R
	for r := range out {
		results = append(results, r)
	}
	return results
}

func main() {
	// A stream with gaps: the timestamps are 1, 2, 3, 6, 7, 14.  Windows are
	// defined over time, so they can hold different numbers of elements.
	elems := func() <-chan sliding.Element[counter, counter, int] {
		return stream(element(1, 3), element(2, 1), element(3, 4), element(6, 1), element(7, 5), element(14, 9))
	}
	// Five windows of four time units that move by two: [1,4], [3,6], [5,8],
	// [7,10], [9,12].  The last one contains no element.
	ws := func() sliding.NextWindow[counter] { return windows(1, 4, 2, 5) }

	sum := func(a, b int) int { return a + b }
	sub := func(a, b int) int { return a - b }

	fmt.Println("Aggregate     ", collect(func(out chan<- int) { sliding.Aggregate(elems(), out, sum, 0, ws()) }))
	fmt.Println("AggregateAssoc", collect(func(out chan<- int) { sliding.AggregateAssoc(elems(), out, sum, 0, ws()) }))
	fmt.Println("AggregateInv  ", collect(func(out chan<- int) { sliding.AggregateInv(elems(), out, sum, sub, 0, ws()) }))

	// Folds may produce a type that differs from the element type.  Both folds
	// append the number to the text; Foldl visits the elements of a window from
	// left to right, Foldr from right to left.
	foldl := func(r string, d int) string { return r + strconv.Itoa(d) }
	foldr := func(d int, r string) string { return r + strconv.Itoa(d) }
	fmt.Printf("AggregateFoldl %q\n", collect(func(out chan<- string) { sliding.AggregateFoldl(elems(), out, foldl, "", ws()) }))
	fmt.Printf("AggregateFoldr %q\n", collect(func(out chan<- string) { sliding.AggregateFoldr(elems(), out, foldr, "", ws()) }))
}
```

Output:

```
Aggregate      [8 5 6 5 0]
AggregateAssoc [8 5 6 5 0]
AggregateInv   [8 5 6 5 0]
AggregateFoldl ["314" "41" "15" "5" ""]
AggregateFoldr ["413" "14" "51" "5" ""]
```

## Timestamps

A timestamp type is any type `T` that implements `Timestamp[T]`.  The package
provides three:

| Type | Represents | Notes |
|---|---|---|
| `TimestampCounter` | A logical counter (`uint64`) | `NewTimestampCounter`, `ToInt`, `Increment`, `Reset`; the simplest choice, for logical time or element positions |
| `TimestampUnix` | Seconds and nanoseconds since 1970 | `NewTimestampUnix(sec, nsec)`, `Integral`, `Fractional`, `ToTime`, `IsValid`, `Elapse`; less overhead than wallclock time |
| `TimestampWallclock` | A `time.Time` | `NewTimestampWallclock`, `Elapse` |

`Elapse(d)` advances a timestamp by a non-negative duration.  `Compare(a, b)`
orders two timestamps of any type, for example to find the latest one.

You can define your own timeline.  This program uses days as timestamps and
two windows (Monday to Tuesday and Wednesday to Thursday):

```go
package main

import (
	"fmt"

	"github.com/flxch/sliding"
)

// Day is a custom timestamp.  A timestamp type T implements
// sliding.Timestamp[T]: it tells whether it lies before or after a window
// (windows include both bounds) and returns itself as its value.
type Day int

func (d Day) Before(w sliding.Window[Day]) bool { return d < w.Left }
func (d Day) After(w sliding.Window[Day]) bool  { return d > w.Right }
func (d Day) Value() Day                        { return d }

func main() {
	type Elem = sliding.Element[Day, Day, string]
	in := make(chan Elem, 5)
	for i, name := range []string{"Mon", "Tue", "Wed", "Thu", "Fri"} {
		in <- sliding.NewElement(Day(i+1), name)
	}
	close(in)

	// Two windows: Monday-Tuesday and Wednesday-Thursday.
	i := 0
	windows := func() (sliding.Window[Day], bool) {
		if i == 2 {
			return sliding.Window[Day]{}, false
		}
		w := sliding.NewWindow(Day(1+2*i), Day(2+2*i))
		i++
		return w, true
	}

	out := make(chan string)
	go func() {
		sliding.Aggregate(in, out, func(a, b string) string { return a + "+" + b }, "", windows)
		close(out)
	}()
	for s := range out {
		fmt.Println(s)
	}
}
```

Output:

```
Mon+Tue
Wed+Thu
```

## Behavior to be aware of

- **End of input.**  The channel functions keep consuming windows after the input
  channel has been closed.  Windows that overlap the data are aggregated from
  the elements that are left, and further windows yield `z`.  With an **unbounded
  window generator** and a closed input, an algorithm therefore never returns.
  Make the generator finite, or stop calling it, for streams that end, or use
  an `Aggregator`, whose `Close` stops at the progress.
- **Windows end first.**  An algorithm returns when the window generator ends.
  It may not have read the whole input, so a writer on an unbuffered `in` can
  block.  Drain the channel or use a buffered one.
- **Blocking.**  The channel operations carry no context, so an algorithm
  cannot be cancelled while it waits.  Close `in` (and keep reading `out`) to
  let it finish.  The `stage` subpackage solves this for pipelines.
- **Data sharing.**  Elements stay in a buffer and are passed to operators
  repeatedly, and the same values may be shared between windows.  Operators must
  not modify their arguments.

## Subpackages

| Package | Purpose |
|---|---|
| [`stage`](stage) | Runs the algorithms as stages of a [`pipeline`](https://github.com/flxch/pipeline) on top of the push aggregators: context cancellation, graceful stop, one `Result` (window and value) per window, a defined end-of-input behavior, watermarks and heartbeats, a policy for late elements, and a merge that takes the minimum of the watermarks. |
| [`stats`](stats) | Mean, variance, and standard deviation over windows (operators for `AggregateInv` and `AggregateAssoc`), for `float64`, `*big.Float`, and `*big.Rat`. |
| [`median`](median) | The median over windows (operators for `AggregateInv`), for any ordered type. |

## Status and open work

The API is not fixed.  The notes on what is still to do are in the package
documentation (`go doc github.com/flxch/sliding`) and in the documentation of
the subpackages.

## Testing

```
go test -race ./...
go test -bench . .
```

## License

BSD License.  See [LICENSE](LICENSE) for details.
