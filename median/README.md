# median

Package `github.com/flxch/sliding/median` computes the **median over sliding
windows**.  It provides the operators `op` and `inv` for
`sliding.AggregateInv`, so the median of a window is updated incrementally in
O(log k) amortized time for every element that enters or leaves a window of k
elements.

```
go get github.com/flxch/sliding
```

The median is not a distributive aggregate: the median of two medians is not
the median of the union.  The window aggregate is therefore a summary of the
whole window, `median.Agg`, which keeps the window's elements in two heaps and
exposes the result in its fields `Median` and `N`.

## Example

The program computes the median of every window of four values, then the
median of words ordered by their length.  Every data item is lifted to an `Agg`
with `median.Single`; `median.Agg[T]{}` is the neutral element for empty
windows; the methods `Combine` and `Remove` of an `Ops` value are `op` and
`inv` of `AggregateInv`.

```go
package main

import (
	"fmt"

	"github.com/flxch/sliding"
	"github.com/flxch/sliding/median"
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
	// The stream: one value per timestamp 1, 2, 3, ...  Every data item is
	// lifted to a median.Agg with median.Single.
	type Elem = sliding.Element[counter, counter, median.Agg[float64]]
	values := []float64{5, 2, 8, 1, 9, 3, 7, 4}
	in := make(chan Elem, len(values))
	for i, v := range values {
		in <- Elem{
			Timestamp: sliding.NewTimestampCounter(uint64(i + 1)),
			Data:      median.Single(v),
		}
	}
	close(in)

	// Order the values with median.Ordered; average the two middle elements of
	// windows with an even number of elements.
	ops := median.NewOps[float64](median.Ordered[float64]{},
		func(lo, hi float64) float64 { return lo + (hi-lo)/2 })

	// Median of every window of four elements.
	out := make(chan median.Agg[float64])
	go func() {
		sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
			median.Agg[float64]{}, windows(4, 5))
		close(out)
	}()

	for a := range out {
		if a.N == 0 {
			fmt.Println("empty window")
			continue
		}
		fmt.Printf("n=%d median=%.1f\n", a.N, a.Median)
	}

	// Strings ordered by length.  Lower picks the lower of the two middle
	// elements, since strings cannot be averaged.
	type SElem = sliding.Element[counter, counter, median.Agg[string]]
	words := []string{"fig", "pear", "apple", "banana", "avocado"}
	sin := make(chan SElem, len(words))
	for i, w := range words {
		sin <- SElem{Timestamp: sliding.NewTimestampCounter(uint64(i + 1)), Data: median.Single(w)}
	}
	close(sin)
	byLen := median.OrderFunc[string](func(a, b string) int { return len(a) - len(b) })
	sops := median.NewOps[string](byLen, median.Lower[string])
	sout := make(chan median.Agg[string])
	go func() {
		sliding.AggregateInv(sin, sout, sops.Combine, sops.Remove, median.Agg[string]{}, windows(4, 2))
		close(sout)
	}()
	for a := range sout {
		fmt.Println(a.Median)
	}
}
```

Output:

```
n=4 median=3.5
n=4 median=5.0
n=4 median=5.5
n=4 median=5.0
n=4 median=5.5
pear
apple
```

## API

| Identifier | Purpose |
|---|---|
| `Single(x)` | Lift a data item to an `Agg` (use it for `Element.Data`) |
| `Agg[T]` | Window aggregate; `Median` is valid if `N > 0`; `Agg[T]{}` is the empty aggregate (pass it as `z`) |
| `NewOps(ord, mid)` | Create the operators for the order `ord` and the middle function `mid` |
| `Ops.Combine`, `Ops.Remove` | `op` and `inv` for `AggregateInv` |
| `Order[T]` | Interface with the single method `Cmp(a, b T) int` |
| `OrderFunc[T]` | Adapts a function to `Order` |
| `Ordered[T]` | Order of every `cmp.Ordered` type (NaN is ordered consistently) |
| `BigInt`, `BigFloat`, `BigRat` | Orders of the `math/big` types |
| `Lower`, `Upper` | `mid` functions that pick one of the two middle elements (work for every type) |
| `BigRatMid`, `BigIntMid`, `BigFloatMid(prec)` | `mid` functions that average the two middle elements of the `math/big` types |

## Ordering

The element type `T` is arbitrary.  Values are compared through an `Order`,
whose method `Cmp` returns a negative number, zero, or a positive number.  This
works for types without the operators `<`, `>`, and `==`, such as `*big.Int`,
`*big.Float`, and `*big.Rat`.  `Cmp` must be a consistent total order and must
not modify its arguments.  Values that compare equal are treated as
interchangeable, so for a custom order such as "by length" the result may be any
of the equal elements.

## Even-sized windows

A window with an even number of elements has two middle elements.  The function
`mid` that you pass to `NewOps` decides the result; it is called with
`lo <= hi` and must not modify its arguments.  `Lower` and `Upper` pick one of
the two and work for every type, which makes them the choice for strings and
other types that cannot be averaged.  For numbers, use an averaging function
such as `BigRatMid` or `func(lo, hi float64) float64 { return lo + (hi-lo)/2 }`.

## Requirements on the caller

`AggregateInv` keeps stream elements in a buffer and passes them to `op` and
`inv` repeatedly.  The package relies on the following:

- It works with `AggregateInv` and its push-based counterpart
  `sliding.NewAggregatorInv` only.  The second argument of `Combine` and
  `Remove` must be a single element created by `Single`, never a merged
  aggregate, which these guarantee and `AggregateAssoc` does not.
- The elements must arrive in timestamp order, as for all algorithms of
  `sliding`; a window is complete once an element after it has arrived.
- `Remove` is only called for elements that are currently in the window.
- Values lifted with `Single` are not modified afterwards.  The heaps store
  your values, not copies, which matters for pointer types such as `*big.Int`.
- The `Median` field of an `Agg` that you receive may alias a value held inside
  the package.  Read it immediately, or copy it if you need it after the next
  window.  (`Median` and `N` themselves are a snapshot and safe to read after
  the aggregate has been sent on a channel.)

## Use with the push aggregator

`sliding.NewAggregatorInv(ops.Combine, ops.Remove, median.Agg[float64]{}, windows)`
gives an `Aggregator` with the same operators.  The caller pushes the elements
and receives the windows through a callback, without a goroutine or a channel.
Check `Agg.N` as with the channel version: a window without elements yields the
zero aggregate.

## Use in pipelines

With the [`stage`](../stage) package, the same operators aggregate a stream of
a `pipeline`:

```go
ops := median.NewOps[float64](median.Ordered[float64]{}, median.Lower[float64])

stamped := stage.Stamp(p, "stamp", readings, func(r Reading) (sliding.TimestampUnix, median.Agg[float64]) {
	return sliding.NewTimestampUnix(r.Sec, 0), median.Single(r.Temp)
})
medians := stage.AggregateInv(p, "median", stamped, ops.Combine, ops.Remove,
	median.Agg[float64]{}, windows)
```

The stage drops late elements by default (see the `stage` README), outputs an
empty window as the zero aggregate, and with `stage.WithSkipEmpty()` outputs
nothing for it.  `stage.WithHeartbeat` and watermarks close windows of a quiet
stream.

## Implementation

The lower half of the window is held in a max-heap and the upper half in a
min-heap, so the median is read from the heap tops.  Elements leaving the window
are removed lazily: each heap has a companion heap of pending deletions, and
matching tops are discarded together.  When pending deletions outnumber live
elements, the heaps are compacted, which bounds memory to O(window size) on
unbounded streams.  Aggregates are value types; buffered single elements are
never mutated.
