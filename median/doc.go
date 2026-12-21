// Package median computes the median over sliding windows. It provides the
// operators op and inv for sliding.AggregateInv, so the median of a window is
// updated incrementally in O(log k) amortized time per element entering or
// leaving a window of k elements.
//
// The median is not a distributive aggregate: the median of two medians is
// not the median of the union. The window aggregate D is therefore a summary
// of the whole window, [Agg], which keeps the window's elements in two heaps.
// Use [Single] to lift each data item to an Agg when building stream
// elements, pass the zero value Agg[T]{} as the neutral element z for empty
// windows, and pass the methods Combine (op) and Remove (inv) of an [Ops]
// value to AggregateInv:
//
//	ops := median.NewOps[float64](median.Ordered[float64]{}, mean)
//
//	out := make(chan median.Agg[float64])
//	go func() {
//		sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
//			median.Agg[float64]{}, ws)
//		close(out)
//	}()
//	for a := range out {
//		if a.N > 0 {
//			fmt.Println(a.Median)
//		}
//	}
//
// Here in carries elements whose Data is median.Single(x), and mean averages
// the two middle elements, for example func(lo, hi float64) float64 {
// return lo + (hi-lo)/2 }.
//
// # Ordering
//
// The element type T is arbitrary. Values are compared through an [Order],
// which has a single method Cmp that returns a negative number, zero or a
// positive number. This makes the package work for types without the
// operators <, > and ==, such as *big.Int, *big.Float and *big.Rat. Ready-made
// orders are [Ordered] (any cmp.Ordered type, with NaN ordered consistently),
// [BigInt], [BigFloat] and [BigRat]. [OrderFunc] adapts a plain function, for
// example to order strings by length.
//
// Cmp must be a consistent total order and must not modify its arguments.
// Values that compare equal are treated as interchangeable.
//
// # Even-sized windows
//
// For a window with an even number of elements there are two middle
// elements. The function mid passed to [NewOps] decides the result. It is
// called with lo <= hi and must not modify its arguments. [Lower] and [Upper]
// pick one of the two elements and work for every type, so they are the
// choice for types that cannot be averaged, such as strings. For numbers,
// [BigRatMid], [BigIntMid] and [BigFloatMid] average the pair.
//
// # Requirements on the caller
//
// AggregateInv keeps stream elements in a buffer and passes them to op and
// inv repeatedly. The package relies on the following:
//
//   - The second argument of Combine and Remove is a single element created
//     by [Single], never a merged aggregate. AggregateInv guarantees this.
//   - Remove is only called for elements that are currently in the window.
//   - Values lifted with Single are not modified afterwards. The heaps store
//     the caller's values, not copies, which matters for pointer types such
//     as *big.Int.
//   - The Median field of an Agg received on the output channel may alias a
//     value held inside the package. Read it immediately, or copy it if it
//     is needed after the next window.
//
// # Implementation
//
// The lower half of the window is held in a max-heap and the upper half in a
// min-heap, so the median is read from the heap tops. Elements leaving the
// window are removed lazily: each heap has a companion heap of pending
// deletions, and matching tops are discarded together. When pending
// deletions outnumber live elements, the heaps are compacted, which bounds
// memory to O(window size) on unbounded streams.
//
// Aggregates are value types. Buffered single elements are never mutated;
// the heap state is allocated when a single element is first combined with
// another, and it is owned by the running aggregate inside AggregateInv.
// Median and N are a snapshot that is safe to read after the aggregate has
// been sent on the output channel.
package median
