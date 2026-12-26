package sliding

import (
    "fmt"
    "math"
    "time"
)


// Different timestamp implementations, i.e., instances of Timestamp[T].


/////////
// Simple integer value.
type TimestampCounter struct {
    value uint64 // the value of the counter
}

// NewTimestampCounter returns the counter timestamp n.
func NewTimestampCounter(n uint64) TimestampCounter {
    return TimestampCounter{value: n}
}

// ToInt returns the value of the counter.
func (ts TimestampCounter) ToInt() uint64 {
    return ts.value
}

// Increment adds one to the counter.  It panics on an overflow.
func (ts *TimestampCounter) Increment() {
    if ts.value == math.MaxUint64 {
        panic("sliding.TtimestampCounter: counter overflow")
    }
    ts.value++
}

// Reset sets the counter to 0.
func (ts *TimestampCounter) Reset() {
    ts.value = 0
}

// Implementation of the interface Timestamp[TimestampCounter]
func (ts TimestampCounter) Before(w Window[TimestampCounter]) bool {
    return ts.value < w.Left.value
}

// After reports whether the counter is greater than the right bound of w.
func (ts TimestampCounter) After(w Window[TimestampCounter]) bool {
    return ts.value > w.Right.value
}

// Value returns the timestamp itself (see Timestamp).
func (ts TimestampCounter) Value() TimestampCounter {
    return ts
}


/////////
// Wallclock time.
type TimestampWallclock struct {
    timeAndDate time.Time // the clock's time of the day and the date
}

// NewTimestampWallclock returns the wallclock timestamp t.
func NewTimestampWallclock(t time.Time) TimestampWallclock {
    return TimestampWallclock{
        timeAndDate: t,
    }
}

// Elapse advances the timestamp by dur.  It panics if dur is negative.
func (ts *TimestampWallclock) Elapse(dur time.Duration) {
    if dur < 0 {
        panic("sliding.TimestampWallclock: negative time elapse")
    }
    ts.timeAndDate = ts.timeAndDate.Add(dur)
}

// Implementation of the interface Timestamp[TimestampWallclock]
func (ts TimestampWallclock) Before(w Window[TimestampWallclock]) bool {
    return ts.timeAndDate.Before(w.Left.timeAndDate)
}

// After reports whether the time is after the right bound of w.
func (ts TimestampWallclock) After(w Window[TimestampWallclock]) bool {
    return ts.timeAndDate.After(w.Right.timeAndDate)
}

// Value returns the timestamp itself (see Timestamp).
func (ts TimestampWallclock) Value() TimestampWallclock {
    return ts
}


/////////
// Unix time.
// Note there is less overhead in this timestamp than with wallclock time.
type TimestampUnix struct {
    sec  uint64 // elapsed seconds since January 1, 1970 UTC
    nsec uint64 // nanoseconds for higher precision [0..999_999_999]
}

// NewTimestampUnix returns the timestamp of s seconds and ns nanoseconds after the
// Unix epoch.  ns should be less than one second (see IsValid).
func NewTimestampUnix(s, ns uint64) TimestampUnix {
    return TimestampUnix{
        sec:  s,
        nsec: ns,
    }
}

// Integral returns the whole seconds since the Unix epoch.
func (ts TimestampUnix) Integral() uint64 {
    return ts.sec
}

// Fractional returns the nanoseconds within the second.
func (ts TimestampUnix) Fractional() uint64 {
    return ts.nsec
}

// ToTime converts the timestamp to a time.Time.  It returns an error if the
// seconds do not fit into an int64.
func (ts TimestampUnix) ToTime() (time.Time, error) {
    sec := int64(ts.sec)
    if sec < 0 {
        return time.Time{}, fmt.Errorf("timestamp overflow")
    }
    return time.Unix(sec, int64(ts.nsec)), nil
}

// IsValid reports whether the nanoseconds are less than one second.
func (ts TimestampUnix) IsValid() bool {
    return ts.nsec <= 999_999_999
}

// Elapse advances the timestamp by dur.  It panics if dur is negative.
func (ts *TimestampUnix) Elapse(dur time.Duration) {
    if dur < 0 {
        panic("sliding.TimestampUnix: negative time elapse")
    }
    ts.nsec += uint64(dur % time.Second)
    if ts.nsec >= uint64(time.Second) {
        ts.nsec -= uint64(time.Second)
        ts.sec++
    }
    ts.sec += uint64(dur / time.Second)
}

// Implementation of interface  Timestamp[TimestampWallclock]
func (ts TimestampUnix) Before(w Window[TimestampUnix]) bool {
    return ts.sec < w.Left.sec || ts.sec == w.Left.sec && ts.nsec < w.Left.nsec
}

// After reports whether the timestamp is after the right bound of w.
func (ts TimestampUnix) After(w Window[TimestampUnix]) bool {
    return ts.sec > w.Right.sec || ts.sec == w.Right.sec && ts.nsec > w.Right.nsec
}

// Value returns the timestamp itself (see Timestamp).
func (ts TimestampUnix) Value() TimestampUnix {
    return ts
}
