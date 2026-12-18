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
package sliding

// TODOs
//
//   - Use deques instead of slices in Aggregate, AggregateInv, AggregateFoldl,
//     AggregateFoldr.
//
//   - Support pipelines.
