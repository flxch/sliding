package sliding


// For timestamps, we must check whether they occur before or after a window.
type Timestamp[T any] interface {
    Before(Window[T]) bool
    After(Window[T]) bool
    // Simple helper because of Go's type system.  Identity function.
    Value() T
}

// A window has a left and a right bound.
type Window[T any] struct {
    Left  T
    Right T
}

// A stream element carries a timestamp and some data.
type Element[TS Timestamp[T], T, D any] struct {
    Timestamp Timestamp[T]
    Data      D
}

// The NextWindow type is a function that returns a window.  If the second
// return value is false, when there are no windows anymore.
type NextWindow[T any] func() (Window[T], bool)

// Type of an operator over the type T.
type Op[T any] func(T, T) T


// Interface of a sliding window aggregator.
// (Not yet supported.)
//type Aggregator[TS Timestamp[T], T, D any] interface {
//    Aggregate(Op[D], Next[Element[TS, T, D]], Next[T], chan<- D)
//}


// NewWindow returns a window covering the time interval from left to right.
// The window must not be empty (panic), i.e., the left timestamp must be less
// than or equal to the right timestamp.
func NewWindow[TS Timestamp[T], T any](left, right TS) Window[TS] {
    l, r := any(left).(Timestamp[T]), Window[T]{Left: right.Value(), Right: right.Value()}
    if !(l.Before(r) || !l.Before(r) && !l.After(r)) {
        panic("sliding.NewWindow: empty window")
    }
    return Window[TS]{
        Left:  left,
        Right: right,
    }
}

// NewElement returns a stream element with timestamp ts and data item d.
func NewElement[TS Timestamp[T], T, D any](ts TS, d D) Element[TS, T, D] {
    return Element[TS, T, D]{
        Timestamp: ts,
        Data:      d,
    }
}

