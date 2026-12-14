// Package sliding provides algorithms for computing stream aggregations over
// sliding windows in Go.
//
// It supports three main sliding window paradigms:
//   - General aggregation (`Aggregate`) for arbitrary operators.
//   - Associative aggregation (`AggregateAssoc`) optimized for associative
//     operators using a binary tree cache structure.
//   - Invertible aggregation (`AggregateInv`) optimized for operators that
//     have an inverse operation.
package sliding

// TODOs:
// * Improve API.
// * Document code and package.
// * Provide implementation that is compatible with the pipeline package.
