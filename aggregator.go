package sliding

import (
    "sync"

    "github.com/flxch/container/option"
    "github.com/gammazero/deque"
)


// An Aggregator is the push-based counterpart of the channel functions
// Aggregate, AggregateAssoc, AggregateInv, AggregateFoldl and AggregateFoldr.
// Instead of reading elements from a channel, the caller pushes them with Push,
// announces the progress of time with Advance, and ends the input with Close.
// For every window that becomes complete, the Aggregator calls the emit
// function with the window and its aggregated value, in window order.
//
// A push aggregator has no goroutines and no channels.  It can therefore be
// driven by a loop that also waits for other events, such as timers or
// watermarks, which a goroutine blocked in a channel function cannot.
//
// A window is complete when an element after the window has been pushed or
// when a watermark after the window has been announced.  An Aggregator computes
// the same values as the corresponding channel function.
//
// The elements must be pushed ordered by their timestamps, like the channel
// functions require.  An Aggregator is not safe for concurrent use.
type Aggregator[TS Timestamp[T], T, D, R any] struct {
    ws      NextWindow[T]
    compute func(w Window[T]) R // computes the value of w from buf

    buf     deque.Deque[Element[TS, T, D]] // elements not yet dropped
    cur     Window[T]                      // the window that is waited for
    haveCur bool                           // whether cur is valid
    empty   bool                           // whether the window of the current emit call has no element
    done    bool                           // whether ws has no more windows
    closed  bool                           // whether Close has been called

    prog    TS   // the progress: the latest element timestamp or watermark
    hasProg bool // whether prog is valid
}

// An Emit function is called by an Aggregator for every complete window.
type Emit[T, R any] func(w Window[T], r R)

// newAggregator returns an Aggregator without a compute function; the
// constructors of the algorithms set it.
func newAggregator[TS Timestamp[T], T, D, R any](ws NextWindow[T]) *Aggregator[TS, T, D, R] {
    return &Aggregator[TS, T, D, R]{ws: ws}
}

// NewAggregator returns an Aggregator that works like Aggregate.
func NewAggregator[TS Timestamp[T], T, D any](op Op[D], z D, ws NextWindow[T]) *Aggregator[TS, T, D, D] {
    a := newAggregator[TS, T, D, D](ws)
    a.compute = func(w Window[T]) D {
        drop(&a.buf, w)
        a.empty = a.buf.Len() == 0 || a.buf.Front().Timestamp.After(w)
        return aggregate(op, z, &a.buf, w)
    }
    return a
}

// NewAggregatorFoldl returns an Aggregator that works like AggregateFoldl.
func NewAggregatorFoldl[TS Timestamp[T], T, D, R any](op func(R, D) R, z R, ws NextWindow[T]) *Aggregator[TS, T, D, R] {
    a := newAggregator[TS, T, D, R](ws)
    a.compute = func(w Window[T]) R {
        drop(&a.buf, w)
        a.empty = a.buf.Len() == 0 || a.buf.Front().Timestamp.After(w)
        return aggregateFoldl(op, z, &a.buf, w)
    }
    return a
}

// NewAggregatorFoldr returns an Aggregator that works like AggregateFoldr.
func NewAggregatorFoldr[TS Timestamp[T], T, D, R any](op func(D, R) R, z R, ws NextWindow[T]) *Aggregator[TS, T, D, R] {
    a := newAggregator[TS, T, D, R](ws)
    a.compute = func(w Window[T]) R {
        drop(&a.buf, w)
        a.empty = a.buf.Len() == 0 || a.buf.Front().Timestamp.After(w)
        return aggregateFoldr(op, z, &a.buf, w)
    }
    return a
}

// NewAggregatorInv returns an Aggregator that works like AggregateInv.
func NewAggregatorInv[TS Timestamp[T], T, D any](op, inv Op[D], z D, ws NextWindow[T]) *Aggregator[TS, T, D, D] {
    a := newAggregator[TS, T, D, D](ws)
    var agg D
    prevL, prevR := -1, -1
    a.compute = func(w Window[T]) D {
        elems := &a.buf
        currL := findLeft(elems, w.Left)
        currR := findRight(elems, w, currL)
        a.empty = currL >= currR
        if currL >= currR {
            agg = z
        } else if recompute(prevL, prevR, currL, currR) {
            agg = elems.At(currL).Data
            for i := currL + 1; i < currR; i++ {
                agg = op(agg, elems.At(i).Data)
            }
        } else {
            for i := prevL; i < currL; i++ {
                agg = inv(agg, elems.At(i).Data)
            }
            for i := prevR; i < currR; i++ {
                agg = op(agg, elems.At(i).Data)
            }
        }
        dropCount := max(0, currL)
        for i := 0; i < dropCount && elems.Len() > 0; i++ {
            elems.PopFront()
        }
        prevL = max(0, prevL-currL)
        prevR = min(elems.Len(), max(0, currR-currL))
        return agg
    }
    return a
}

// NewAggregatorAssoc returns an Aggregator that works like AggregateAssoc.
func NewAggregatorAssoc[TS Timestamp[T], T, D any](op Op[D], z D, ws NextWindow[T]) *Aggregator[TS, T, D, D] {
    a := newAggregator[TS, T, D, D](ws)
    S := &slider[TS, T, D]{
        // The elements of a complete window are in the buffer, so that pulling
        // does not block.  An empty buffer is the end of the available input.
        pull: func() (Element[TS, T, D], bool) {
            if a.buf.Len() == 0 {
                var none Element[TS, T, D]
                return none, false
            }
            return a.buf.PopFront(), true
        },
        op:   option.LiftOp(op),
        pool: sync.Pool{
            New: func() any { return nil },
        },
    }
    t := leaf[T, D]()
    a.compute = func(w Window[T]) D {
        t = S.slide(w, t)
        a.empty = t.isLeaf()
        if t.isLeaf() {
            return z
        }
        return t.extract()
    }
    return a
}

// Push adds the element e to the input.  For every window that e completes,
// emit is called.  It does nothing after Close or after the window generator
// has ended.
func (a *Aggregator[TS, T, D, R]) Push(e Element[TS, T, D], emit Emit[T, R]) {
    if a.closed || a.done {
        return
    }
    a.buf.PushBack(e)
    a.progress(e.Timestamp)
    a.drain(emit)
}

// Advance announces that no element with a timestamp earlier than ts follows (a
// watermark).  For every window that ts completes, emit is called.  A
// watermark that is not later than the progress so far is ignored.
func (a *Aggregator[TS, T, D, R]) Advance(ts TS, emit Emit[T, R]) {
    if a.closed || a.done {
        return
    }
    a.progress(ts)
    a.drain(emit)
}

// Close ends the input.  It emits the remaining windows that begin no later
// than the progress, i.e., the latest element timestamp or watermark, and
// drops the windows that lie beyond it.  A window that is only partly covered
// by the progress is emitted with what it contains.  Without any element or
// watermark, nothing is emitted.  After Close, the Aggregator does nothing.
func (a *Aggregator[TS, T, D, R]) Close(emit Emit[T, R]) {
    if a.closed {
        return
    }
    a.closed = true
    for {
        w, ok := a.window()
        if !ok || !a.hasProg || a.prog.Before(w) {
            return
        }
        emit(w, a.compute(w))
        a.haveCur = false
    }
}

// Empty reports whether the window of the emit call in progress contained no
// element, so that its value is the neutral element z.  It is only meaningful
// inside an Emit function.
func (a *Aggregator[TS, T, D, R]) Empty() bool {
    return a.empty
}

// Progress returns the latest element timestamp or watermark, and false if
// there is none yet.
func (a *Aggregator[TS, T, D, R]) Progress() (TS, bool) {
    return a.prog, a.hasProg
}

// Buffered returns the number of elements that are held for windows to come.
func (a *Aggregator[TS, T, D, R]) Buffered() int {
    return a.buf.Len()
}

// progress advances the progress to ts if ts is later.  An earlier or equal
// timestamp, such as an outdated watermark, changes nothing.
func (a *Aggregator[TS, T, D, R]) progress(ts TS) {
    if !a.hasProg || Compare(ts, a.prog) > 0 {
        a.prog, a.hasProg = ts, true
    }
}

// window returns the window that is waited for.
func (a *Aggregator[TS, T, D, R]) window() (Window[T], bool) {
    if !a.haveCur {
        if a.done {
            return a.cur, false
        }
        w, ok := a.ws()
        if !ok {
            a.done = true
            a.buf.Clear()
            return w, false
        }
        a.cur, a.haveCur = w, true
    }
    return a.cur, true
}

// drain emits all windows that are complete.
func (a *Aggregator[TS, T, D, R]) drain(emit Emit[T, R]) {
    for {
        w, ok := a.window()
        if !ok || !a.hasProg || !a.prog.After(w) {
            return
        }
        emit(w, a.compute(w))
        a.haveCur = false
    }
}
