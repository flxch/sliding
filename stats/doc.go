// Package stats computes the mean, the variance and the standard deviation
// over sliding windows. It provides the operators op and inv for both
// sliding.AggregateInv and sliding.AggregateAssoc.
//
// The window aggregate D is [Agg], a mergeable summary of three values: the
// number of elements N, their mean, and M2, the sum of squared deviations
// from the mean. Two summaries are merged with the parallel update of
// Welford's algorithm by Chan et al. This is numerically much better behaved
// than the sums of values and of squares, whose difference loses precision
// through cancellation when the mean is large compared to the spread. The
// merge is associative, and it can be inverted, so one summary type serves
// both aggregation functions:
//
//   - [Ops.Combine] is op. It is associative and has the zero value Agg[T]{}
//     as its neutral element, which is passed as z for empty windows.
//   - [Ops.Remove] is inv. Only AggregateInv needs it.
//
// # Usage
//
// Create an [Ops] value from the arithmetic of the number type, lift each
// data item with [Ops.Single], and read the results from the aggregates on
// the output channel:
//
//	ops := stats.NewOps[float64](stats.Float64{})
//
//	out := make(chan stats.Agg[float64])
//	go func() {
//		sliding.AggregateInv(in, out, ops.Combine, ops.Remove,
//			stats.Agg[float64]{}, ws)
//		close(out)
//	}()
//	for a := range out {
//		if mean, ok := a.Mean(); ok {
//			variance, _ := ops.Variance(a)
//			stddev, _ := ops.StdDev(a, math.Sqrt)
//			fmt.Println(mean, variance, stddev)
//		}
//	}
//
// With AggregateAssoc, pass only ops.Combine:
//
//	sliding.AggregateAssoc(in, out, ops.Combine, stats.Agg[float64]{}, ws)
//
// The accessors report false for windows that are too small: [Agg.Mean],
// [Ops.Variance] and [Ops.StdDev] for an empty window, [Ops.SampleVariance]
// and [Ops.SampleStdDev] for fewer than two elements. Variance and StdDev
// use the divisor N (population), the Sample variants use N-1.
//
// # Number types
//
// The package is generic over the number type T, which is not restricted by
// a type constraint. A constraint such as ~int | ~float64 cannot cover
// *big.Int, *big.Float or *big.Rat, because they have no operator +.
// Instead, the arithmetic is supplied as an [Arith] value with the
// operations FromInt, Add, Sub, Mul, Quo and Cmp. Ready-made
// implementations are [Float64], [BigFloat] (with a fixed precision in bits)
// and [BigRat] (exact). For other types, such as float32, implement the six
// methods.
//
// The standard deviation needs a square root, which not every number type
// has (*big.Rat does not). The functions [Ops.StdDev] and [Ops.SampleStdDev]
// therefore take the square root as an argument, for example math.Sqrt or
// the Sqrt method of [BigFloat].
//
// *big.Int is not suitable as T, because Quo truncates and the mean would be
// wrong. Lift integers to *big.Rat instead.
//
// # Requirements on the caller
//
// AggregateInv keeps stream elements in a buffer and passes them to op and
// inv repeatedly, and the same values are shared between windows. The
// package relies on the following:
//
//   - The methods of Arith are pure: they do not modify their arguments and
//     they return fresh values that are never modified later. For the
//     math/big types this means not using the receiver-writing style on an
//     argument, as BigFloat and BigRat do. Quo is only called with a
//     positive divisor.
//   - Remove is only called for elements that are currently in the window.
//   - Values lifted with Single are not modified afterwards.
//
// # Numerical behavior
//
// Remove subtracts, so for inexact types such as float64 and *big.Float,
// rounding errors can accumulate over a long stream with AggregateInv.
// Variance is more sensitive than the mean, because it is a difference of
// nearly equal quantities when the spread is small. Remove clamps M2 at
// zero so that the variance never becomes negative, but this does not remove
// the drift. For long streams, or values with a large mean, AggregateAssoc is
// safer, because it only merges summaries. Merging is associative only up to
// rounding for inexact types, so results can differ in the last digits
// depending on how the library groups operations.
//
// With exact arithmetic such as [BigRat] there is no rounding, so
// AggregateInv and AggregateAssoc give identical results and no drift
// occurs. The numerators and denominators grow with the data, though, and
// every operation allocates, so the arithmetic dominates the running time.
//
// Aggregates are plain value types, so they can be sent on the output
// channel and read afterwards. For an empty aggregate the mean and M2 are
// never read, so a nil *big.Float or *big.Rat inside the zero value is fine.
package stats
