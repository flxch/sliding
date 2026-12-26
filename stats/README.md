# stats

Package `github.com/flxch/sliding/stats` computes the **mean, variance, and
standard deviation over sliding windows**.  It provides the operators `op` and
`inv` for both `sliding.AggregateInv` and `sliding.AggregateAssoc`.

```
go get github.com/flxch/sliding
```

The window aggregate is `stats.Agg`, a mergeable summary of three values: the
number of elements `N`, their mean, and `M2`, the sum of squared deviations from
the mean.  Two summaries are merged with the parallel update of Welford's
algorithm by Chan et al., which is numerically much better behaved than sums of
values and of squares: their difference loses precision through cancellation
when the mean is large compared to the spread.  The merge is associative and can
be inverted, so one summary type serves both aggregation functions.

## Example

The program computes mean, variance, and standard deviation of every window of
four values with `AggregateInv` and `float64`, and then the exact results with
`AggregateAssoc` and `*big.Rat`.  Every data item is lifted to an `Agg` with
`ops.Single`; `stats.Agg[T]{}` is the neutral element for empty windows.

```go
package main

import (
	"fmt"
	"math"
	"math/big"

	"github.com/flxch/sliding"
	"github.com/flxch/sliding/stats"
)

type counter = sliding.TimestampCounter

// Windows [1,4], [2,5], ... (count windows in total).
func windows(size, count uint64) sliding.NextWindow[counter] {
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

func main() {
	ops := stats.NewOps[float64](stats.Float64{})

	// The stream: one value per timestamp 1, 2, 3, ...  Every data item is
	// lifted to a stats.Agg with ops.Single.
	type Elem = sliding.Element[counter, counter, stats.Agg[float64]]
	values := []float64{4, 8, 6, 2, 10, 12, 3, 9}
	in := make(chan Elem, len(values))
	for i, v := range values {
		in <- Elem{
			Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
			Data:      ops.Single(v),
		}
	}
	close(in)

	// Mean, variance, and standard deviation of every window of four elements.
	out := make(chan stats.Agg[float64])
	go func() {
		sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
			stats.Agg[float64]{}, windows(4, 5))
		close(out)
	}()

	for a := range out {
		mean, ok := a.Mean()
		if !ok {
			fmt.Println("empty window")
			continue
		}
		variance, _ := ops.Variance(a)
		stddev, _ := ops.StdDev(a, math.Sqrt)
		fmt.Printf("n=%d mean=%.2f variance=%.2f stddev=%.2f\n", a.N, mean, variance, stddev)
	}

	// The same with exact arithmetic and AggregateAssoc, which needs no inverse.
	rops := stats.NewOps[*big.Rat](stats.BigRat{})
	type RElem = sliding.Element[counter, counter, stats.Agg[*big.Rat]]
	rin := make(chan RElem, len(values))
	for i, v := range values {
		rin <- RElem{
			Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
			Data:      rops.Single(big.NewRat(int64(v), 1)),
		}
	}
	close(rin)
	rout := make(chan stats.Agg[*big.Rat])
	go func() {
		sliding.AggregateAssoc(rin, rout, rops.Combine, stats.Agg[*big.Rat]{}, windows(4, 5))
		close(rout)
	}()
	for a := range rout {
		mean, _ := a.Mean()
		variance, _ := rops.Variance(a)
		fmt.Println(mean.RatString(), variance.RatString())
	}
}
```

Output:

```
n=4 mean=5.00 variance=5.00 stddev=2.24
n=4 mean=6.50 variance=8.75 stddev=2.96
n=4 mean=7.50 variance=14.75 stddev=3.84
n=4 mean=6.75 variance=18.69 stddev=4.32
n=4 mean=8.50 variance=11.25 stddev=3.35
5 5
13/2 35/4
15/2 59/4
27/4 299/16
17/2 45/4
```

## API

| Identifier | Purpose |
|---|---|
| `NewOps(arith)` | Create the operators for the number type described by `arith` |
| `Ops.Single(x)` | Lift a data item to an `Agg` (use it for `Element.Data`) |
| `Ops.Combine` | `op`: merges two summaries; associative, neutral element `Agg[T]{}` |
| `Ops.Remove` | `inv`: removes a summary from another; only `AggregateInv` needs it |
| `Agg[T]` | Window aggregate; field `N`; `Mean()` |
| `Ops.Variance`, `Ops.StdDev(a, sqrt)` | Population variance and standard deviation (divisor N) |
| `Ops.SampleVariance`, `Ops.SampleStdDev(a, sqrt)` | Sample variance and standard deviation (divisor N-1) |
| `Arith[T]` | The six operations `FromInt`, `Add`, `Sub`, `Mul`, `Quo`, `Cmp` |
| `Float64`, `BigFloat{Prec}`, `BigRat` | Ready-made arithmetic for `float64`, `*big.Float` (with `Prec` bits, and a `Sqrt` method), and `*big.Rat` (exact) |

The accessors report `false` for windows that are too small: `Agg.Mean`,
`Ops.Variance`, and `Ops.StdDev` for an empty window; `Ops.SampleVariance` and
`Ops.SampleStdDev` for fewer than two elements.

## Number types

The package is generic over the number type `T`, which is not restricted by a
type constraint.  A constraint such as `~int | ~float64` cannot cover `*big.Int`,
`*big.Float`, or `*big.Rat`, because they have no operator `+`.  Instead, the
arithmetic is supplied as an `Arith` value.  For other types, such as `float32`,
implement the six methods.

The standard deviation needs a square root, which not every number type has
(`*big.Rat` does not).  `StdDev` and `SampleStdDev` therefore take the square
root as an argument, for example `math.Sqrt` or the `Sqrt` method of `BigFloat`.

`*big.Int` is not suitable as `T`, because `Quo` truncates and the mean would be
wrong.  Lift integers to `*big.Rat` instead.

## Choosing the aggregation

- `AggregateInv` updates a window from the previous one using `Remove`, which
  avoids recomputing large windows from scratch.
- `AggregateAssoc` only merges summaries and needs no inverse.  For inexact types
  it is safer on long streams or values with a large mean (see below).
- Both exist as channel functions and as push-based aggregators
  (`sliding.NewAggregatorInv` and `sliding.NewAggregatorAssoc`), which take the
  same operators; see the `sliding` README.
- With exact arithmetic such as `BigRat`, both give identical results and there
  is no drift.  The numerators and denominators grow with the data, though, and
  every operation allocates, so the arithmetic dominates the running time.

## Numerical behavior

`Remove` subtracts, so for inexact types such as `float64` and `*big.Float`,
rounding errors can accumulate over a long stream with `AggregateInv`.  The
variance is more sensitive than the mean, because it is a difference of nearly
equal quantities when the spread is small.  `Remove` clamps `M2` at zero so that
the variance never becomes negative, but this does not remove the drift.  Merging
is associative only up to rounding for inexact types, so results can differ in
the last digits depending on how the library groups operations.

## Requirements on the caller

`AggregateInv` keeps stream elements in a buffer and passes them to `op` and
`inv` repeatedly, and the same values are shared between windows.  The package
relies on the following:

- The elements arrive in timestamp order, as for all algorithms of `sliding`.
  A window is complete once an element after it has arrived.
- The methods of `Arith` are pure: they do not modify their arguments, and they
  return fresh values that are never modified later.  For the `math/big` types
  this means not using the receiver-writing style on an argument, as `BigFloat`
  and `BigRat` do.  `Quo` is only called with a positive divisor.
- `Remove` is only called for elements that are currently in the window.
- Values lifted with `Single` are not modified afterwards.

Aggregates are plain value types, so they can be sent on a channel and read
afterwards.

## Use in pipelines

With the [`stage`](../stage) package, the same operators aggregate a stream of
a `pipeline`:

```go
ops := stats.NewOps[float64](stats.Float64{})

stamped := stage.Stamp(p, "stamp", readings, func(r Reading) (sliding.TimestampUnix, stats.Agg[float64]) {
	return sliding.NewTimestampUnix(r.Sec, 0), ops.Single(r.Temp)
})
aggs := stage.AggregateInv(p, "stats", stamped, ops.Combine, ops.Remove,
	stats.Agg[float64]{}, windows)
```

The stage drops late elements by default (see the `stage` README), outputs an
empty window as the zero aggregate (the neutral element `stats.Agg[float64]{}`
you pass), and with `stage.WithSkipEmpty()` outputs nothing for it.  Watermarks
and `stage.WithHeartbeat` close windows of a quiet stream.

The `stage` README has a complete example.
