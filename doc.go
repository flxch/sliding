// Package sliding provides algorithms for computing stream aggregations over
// sliding windows in Go.
//
// It supports three main sliding window paradigms:
//   - General aggregation (`Aggregate`, `NewAggregation`) for arbitrary
//     operators.
//   - Associative aggregation (`AggregateAssoc`) optimized for associative
//     operators using a binary tree cache structure.
//   - Invertible aggregation (`AggregateInv`, `NewAggregationInv`) optimized
//     for operators that have an inverse operation.
package sliding

// TODOs:
// * Improve API.
// * Document code and package.
// * Provide implementation that is compatible with the pipeline package.
// * We could use a pool for the tree nodes for the AggregateAssoc function.
//   Note that Go is slow in allocating memory and many nodes might get created
//   at a high rate.  It also reduces the burden on the garbage collector.
