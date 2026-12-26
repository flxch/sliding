package stage

import (
	"log/slog"
	"time"

	"github.com/flxch/pipeline"
	"github.com/flxch/sliding"
)

// A LatePolicy decides what a stage does with a late element: an element whose
// timestamp is earlier than the stage's progress, i.e., earlier than the
// latest element or watermark seen so far.  The aggregation algorithms
// require ordered input, so a late element would be misplaced.
type LatePolicy int

// The late policies.
const (
	// LateDrop discards the late element.  This is the default.
	LateDrop LatePolicy = iota
	// LateLog discards the late element and logs it with slog.Default.
	LateLog
	// LateFail ends the stage with an error (ErrLate).
	LateFail
	// LateIgnore passes the late element on to the algorithm anyway.  The
	// result of the windows it belongs to is then unspecified.
	LateIgnore
)

// config holds the settings of an aggregation stage.
type config struct {
	pipe      []pipeline.Option
	skipEmpty bool
	late      LatePolicy
	// The following options depend on the types of the stage.  They are stored
	// untyped and checked when the stage is added.
	onLate    any // func(sliding.Element[TS, T, D])
	isMark    any // func(D) bool
	punct     any // func(sliding.Element[TS, T, D]) (TS, bool)
	heartbeat *heartbeatSpec
}

// heartbeatSpec holds the arguments of WithHeartbeat.
type heartbeatSpec struct {
	interval time.Duration
	now      any // func() TS
}

// An Option configures an aggregation stage.  Options that depend on the types
// of the stage are built with generic constructors and checked when the stage is
// added: a mismatch is reported by Start as an error that wraps
// pipeline.ErrOptionType.
type Option func(*config)

// newConfig applies the options to a new config.
func newConfig(opts []Option) *config {
	c := &config{}
	for _, o := range opts {
		o(c)
	}
	return c
}

// Pipeline passes pipeline options (buffer size, logger, error policy, ...) to
// the stage's underlying pipeline stage.
func Pipeline(opts ...pipeline.Option) Option {
	return func(c *config) { c.pipe = append(c.pipe, opts...) }
}

// WithSkipEmpty makes the stage output no result for a window that contains no
// element.  By default it outputs the neutral element z for such a window.
func WithSkipEmpty() Option { return func(c *config) { c.skipEmpty = true } }

// WithLatePolicy sets what the stage does with late elements; see LatePolicy.
func WithLatePolicy(p LatePolicy) Option { return func(c *config) { c.late = p } }

// WithOnLate installs a hook that is called with every late element, whatever
// the late policy.  It is called in the stage's goroutine.
func WithOnLate[TS sliding.Timestamp[T], T, D any](fn func(sliding.Element[TS, T, D])) Option {
	return func(c *config) { c.onLate = fn }
}

// WithMarks declares which elements are watermarks.  A watermark is an element
// whose data item isMark recognizes; its timestamp is the watermark: "no
// element with an earlier timestamp follows".  The stage does not pass
// watermarks to the algorithm.  A watermark completes all windows that end
// before it.  A watermark that is not later than the progress so far is
// outdated and ignored.
//
// The pipeline designer chooses the data type D so that it can carry a mark,
// for example a struct with a Mark flag, and must make sure that the stages
// before the aggregation forward the marks.
func WithMarks[D any](isMark func(D) bool) Option {
	return func(c *config) { c.isMark = isMark }
}

// WithPunctuation lets the stage derive a watermark from the elements: after
// each element, f is called, and if it returns true, its timestamp is a
// watermark.  Typical uses are "an end-of-batch element completes everything
// before it" or "the watermark is the element's timestamp minus a lag" for
// input that is ordered up to a bounded lag.
func WithPunctuation[TS sliding.Timestamp[T], T, D any](f func(sliding.Element[TS, T, D]) (TS, bool)) Option {
	return func(c *config) { c.punct = f }
}

// WithHeartbeat makes the stage announce a watermark every interval: at each
// beat, now is called and its result is a watermark.  This closes windows
// even when no elements arrive.  For a clock-driven watermark with a lag,
// return the current time minus the lag.  Windows that now completes are
// output at the beat; the beats stop when the input ends.
//
// A watermark makes later elements with smaller timestamps late, so now must
// stay behind the timestamps of the elements still to come; see LatePolicy.
func WithHeartbeat[TS sliding.Timestamp[T], T any](interval time.Duration, now func() TS) Option {
	return func(c *config) { c.heartbeat = &heartbeatSpec{interval: interval, now: now} }
}

// lateLog logs a dropped late element.  The stage has no logger of its own, so
// it uses the default logger of log/slog.
func lateLog(name string, ts any) {
	slog.Default().Warn("late element dropped", "stage", name, "timestamp", ts)
}
