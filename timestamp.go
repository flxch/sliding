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

func NewTimestampCounter(n uint64) TimestampCounter {
    return TimestampCounter{value: n}
}

func (ts TimestampCounter) ToInt() uint64 {
    return ts.value
}

func (ts *TimestampCounter) Increment() {
    if ts.value == math.MaxUint64 {
        panic("sliding.TtimestampCounter: counter overflow")
    }
    ts.value++
}

func (ts *TimestampCounter) Reset() {
    ts.value = 0
}

// Implementation of the interface Timestamp[TimestampCounter]
func (ts TimestampCounter) Before(w Window[TimestampCounter]) bool {
    return ts.value < w.Left.value
}

func (ts TimestampCounter) After(w Window[TimestampCounter]) bool {
    return ts.value > w.Right.value
}

func (ts TimestampCounter) Value() TimestampCounter {
    return ts
}


/////////
// Wallclock time.
type TimestampWallclock struct {
    timeAndDate time.Time // the clock's time of the day and the date
}

func NewTimestampWallclock(t time.Time) TimestampWallclock {
    return TimestampWallclock{
        timeAndDate: t,
    }
}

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

func (ts TimestampWallclock) After(w Window[TimestampWallclock]) bool {
    return ts.timeAndDate.After(w.Right.timeAndDate)
}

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

func NewTimestampUnix(s, ns uint64) TimestampUnix {
    return TimestampUnix{
        sec:  s,
        nsec: ns,
    }
}

func (ts TimestampUnix) Integral() uint64 {
    return ts.sec
}

func (ts TimestampUnix) Fractional() uint64 {
    return ts.nsec
}

func (ts TimestampUnix) ToTime() (time.Time, error) {
    sec := int64(ts.sec)
    if sec < 0 {
        return time.Time{}, fmt.Errorf("timestamp overflow")
    }
    return time.Unix(sec, int64(ts.nsec)), nil
}

func (ts TimestampUnix) IsValid() bool {
    return ts.nsec <= 999_999_999
}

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

func (ts TimestampUnix) After(w Window[TimestampUnix]) bool {
    return ts.sec > w.Right.sec || ts.sec == w.Right.sec && ts.nsec > w.Right.nsec
}

func (ts TimestampUnix) Value() TimestampUnix {
    return ts
}
