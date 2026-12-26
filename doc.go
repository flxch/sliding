// Package sliding provides algorithms for computing stream aggregations over
// sliding windows in Go.
//
// Core Types
//
//   - Timestamps: Timestamps are generic types implementing the Timestamp[T]
//     interface, which provides before/after comparisons relative to a time
//      window.  Built-in implementations include counter-based timestamps
//      (`TimestampCounter`), wallclock time timestamps (`TimestampWallclock`), and
//      Unix time timestamps (`TimestampUnix`).
//
//   - Windows: A Window[T] defines a time interval with a left (start) and
//     right (end) bound. Windows are generated iteratively using the
//     `NextWindow[T]` function type.
//
//   - Elements: Stream elements (`Element[TS, T, D]`) pair a timestamp (`TS`)
//     with a data item (`D`).
//
// Supported Aggregation Functions
//
//   - General Aggregation (`Aggregate`): Performs sliding window aggregations
//     using arbitrary binary reduction operators (`Op[D]`). Ideal for
//     general-purpose use and non-associative operators.
//
//   - Associative Aggregation (`AggregateAssoc`): Optimized for associative
//     operators. It maintains a binary tree cache structure under the hood to
//     reuse previously computed sub-aggregations across overlapping windows.
//
//   - Invertible Aggregation (`AggregateInv`): Optimized for operators that
//     have an inverse operation (`op` and `inv`). It incrementally updates
//     aggregations by applying the inverse operator to elements leaving the
//     window and the forward operator to elements entering the window.
//
//   - Folding Aggregation (`AggregateFoldl` & `AggregateFoldr`): Supports
//     window folding operations with left (`AggregateFoldl`) and right
//     (`AggregateFoldr`) accumulators (`R`), enabling general reduction types
//     across windows.
//
// Push-Based Aggregators
//
// Every algorithm is also available as an [Aggregator] that the caller drives
// with Push (an element), Advance (a watermark) and Close (end of input).  An
// Aggregator has no goroutines and no channels, so a caller can wait for
// elements, timers and watermarks in one loop.  The stage subpackage runs
// aggregators as pipeline stages.  [Compare] orders two timestamps of any type.
//
// # To do
//
//   - Unify the channel functions and the Aggregators.  The channel functions
//     could become thin wrappers around the Aggregators once Aggregator.Close
//     has a mode that keeps emitting windows until the window generator ends,
//     as the channel functions do.  The Aggregator tests use the channel
//     functions as an oracle, so keep both until then.
//   - Compare takes two calls of Before and After.  A Compare method of the
//     Timestamp interface would be faster, but it would break timestamp types
//     of users; an optional interface that Compare checks is an alternative.
//   - Benchmark the Aggregators against the channel functions for each
//     algorithm (only whole pipelines have been measured), and reduce the
//     allocations of AggregateAssoc in the push version.
//   - The Aggregators do not check the order of the elements.  Late elements
//     are the caller's business (see the stage package).
//   - There is no way to make a window generator skip ahead over a long gap; a
//     generator that jumps can be written by the user.
//   - Examples exist for Aggregator only; add examples for the other
//     constructors and for Compare.
//   - The code was tested on a derived Go 1.24 tree only; run the tests with
//     Go 1.27.
package sliding

