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
// stage's own goroutine only.  The pipeline does not order elements; after a
// merge, the pipeline designer must restore the order if the stage needs it.
// The stage defends the contract: it tracks the progress (the latest element
// timestamp or watermark), and an element that is earlier than the progress is
// late.  The late policy ([WithLatePolicy]) decides what happens with it: drop
// it (the default), log it, end the stage with [ErrLate], or pass it on
// anyway.  [WithOnLate] installs a hook.
//
// A window is output when the stream has passed it (an element after the
// window has arrived), when a watermark has passed it, or when the input has
// ended.  A watermark says "no element with an earlier timestamp follows".
// Watermarks come from three places:
//
//   - elements of the stream that [WithMarks] recognizes (the pipeline designer
//     puts a mark flag into the data type D and forwards it through the stages
//     in between),
//   - [WithPunctuation], which derives a watermark from an element, and
//   - [WithHeartbeat], a clock-driven watermark that closes windows although
//     no element arrives.
//
// A watermark that is not later than the progress is outdated and ignored.
// [MergeMin] merges streams so that the merged watermark is the minimum over
// the inputs.  With [WithSkipEmpty], windows without elements are not output.
//
// When the input ends (the sources have finished or Stop was called), the stage
// outputs the remaining windows that begin at or before the progress, i.e.,
// the timestamp of the last element or watermark; the final windows may thus
// be partial.  Windows after the progress are not output, whether the window
// generator is finite or not, so an unbounded generator is fine.  Windows
// without elements before that point yield the neutral element.  If the window
// generator ends earlier than the input, the stage discards the rest of the
// input.
//
// When the pipeline is aborted, the stage stops without finishing the current
// window.
//
// A panic in an operator is recovered and ends the stage like an error; see
// pipeline.ProcessFunc.
//
// # Implementation
//
// A stage is one pipeline.AddProcess goroutine that drives a push-based
// sliding.Aggregator.  There are no helper goroutines and no private channels.
//
// # To do
//
//   - Late elements are only reported by the hook of [WithOnLate]; there is no
//     counter in the pipeline statistics.  [LateLog] logs with slog.Default and
//     should use the logger of the pipeline.
//   - The results carry no watermarks, so a second timed stage behind an
//     aggregation cannot progress through marks.  An option that makes the stage
//     forward the progress as a mark could change that.
//   - There is no reorder stage.  After a merge, the pipeline designer must
//     restore the order (see TestMergeMinReorderAggregate for an example); a
//     library stage that holds elements back until a watermark has passed them,
//     with a late policy, is future work.  Its home is open: this package or a
//     package of its own.  The generic order check WithOrderCheck of the
//     pipeline is planned as well.
//   - WithHeartbeat is periodic only; there is no idle variant.  Heartbeats on
//     the Stamp stage with pipeline.WithTick are possible but have no example.
//   - A watermark far ahead of the last window makes the stage output one result
//     per skipped window, and WithSkipEmpty still iterates over them.
//   - The cost of the late check (one Compare per element) and of the marks has
//     not been benchmarked separately.
//   - The tests with heartbeats use real timers; use testing/synctest.
//   - The code was tested on a derived Go 1.24 tree only; run the tests with
//     Go 1.27.
package stage
