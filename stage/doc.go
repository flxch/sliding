// Package stage adds windowed aggregation to pipelines built with
// github.com/flxch/pipeline.  Each function wraps the algorithm of the same
// name in package sliding as a pipeline stage:
//
//	Stream[Element[TS, T, D]] --Aggregate*--> Stream[Result[T, D]]
//
// Use [Stamp] to turn the items of an ordinary stream into timestamped
// elements.  Every window yields one [Result] that carries the window and the
// aggregated value, in window order.
//
// # Semantics in a pipeline
//
// The elements must arrive in timestamp order, and the windows must move to
// the right, as sliding requires.  The window generator is called from the
// stage's own goroutine only.
//
// A window is output when the stream has passed it (an element after the
// window has arrived) or when the input has ended.  A quiet stream therefore
// delays the output of the last window until the next element or the end of
// the input arrives.
//
// When the input ends (the sources have finished or Stop was called), the stage
// outputs the remaining windows that begin at or before the timestamp of the
// last element; the final windows may thus be partial.  Windows after the last
// element are not output, whether the window generator is finite or not, so an
// unbounded generator is fine.  Windows without elements before that point
// yield the neutral element.  If the window generator ends earlier than the
// input, the stage discards the rest of the input.
//
// When the pipeline is aborted, the stage stops without finishing the current
// window.
//
// A panic in an operator is recovered and ends the stage like an error; see
// pipeline.ProcessFunc.
package stage
