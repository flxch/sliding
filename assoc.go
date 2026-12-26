package sliding

import (
    "sync"
    "github.com/flxch/container/option"
)


// label holds the time window [Left, Right] covered by a node and its
// aggregated value.  `aggregation` is `some(v)` if the aggregation over
// `window` has already been computed, or `none` if it was cleared/discharged.
type label[T, D any] struct {
    window      Window[T]
    aggregation option.Option[D]
}

// tree represents a binary tree where nodes carry the window range and optional
// aggregated value.
type tree[T, D any] struct {
    data  label[T, D]
    left  *tree[T, D]
    right *tree[T, D]
}

// Tree constructors.

// leaf returns the tree that is a leaf.
func leaf[T, D any]() *tree[T, D] {
    return nil
}

// singleton returns the tree with the aggregated value elem.Data and timestamp
// elem.Timestamp.
func singleton[TS Timestamp[T], T, D any](get func() *tree[T, D], elem Element[TS, T, D]) *tree[T, D] {
    d := label[T, D]{
        window:      Window[T]{Left: elem.Timestamp.Value(), Right: elem.Timestamp.Value()},
        aggregation: option.Some(elem.Data),
    }

    t := get()
    if t != nil {
        t.data = d
    } else {
        t = &tree[T, D]{data: d}
    }
    return t
}

// combine merges two trees into a new tree whose aggregation is
// op(t1.aggregation, t2.aggregation).
func combine[T, D any](get func() *tree[T, D], op Op[option.Option[D]], t1, t2 *tree[T, D]) *tree[T, D] {
    switch {
    case t1.isLeaf():
        return t2
    case t2.isLeaf():
        return t1
    default:
        d := label[T, D]{
            window:      Window[T]{Left: t1.data.window.Left, Right: t2.data.window.Right},
            aggregation: op(t1.data.aggregation, t2.data.aggregation),
        }
        t := get()
        if t != nil {
            t.data, t.left, t.right = d, discharge(t1), t2
        } else {
            t = &tree[T, D]{data: d, left: discharge(t1), right: t2}
        }
        return t
    }
}

// discharge clears the aggregation of t (the tree is kept for its structure and
// window bounds only) and returns t.
func discharge[T, D any](t *tree[T, D]) *tree[T, D] {
    t.data.aggregation = option.None[D]()
    return t
}


// isLeaf reports whether t is the empty tree.
func (t *tree[T, D]) isLeaf() bool {
    return t == nil
}

// extract returns the aggregated value of t.  It panics for the empty tree and
// for a tree whose value was cleared.
func (t *tree[T, D]) extract() D {
    if t.isLeaf() || t.data.aggregation.IsNone() {
        panic("sliding.AggregateAssoc: no aggregated value at tree")
    }
    return t.data.aggregation.Value()
}

// from returns the left bound of the window of t as a timestamp.
func (t *tree[T, D]) from() Timestamp[T] {
    if t.isLeaf() {
        panic("sliding.AggregateAssoc: no timespan at tree")
    }
    from, ok := any(t.data.window.Left).(Timestamp[T])
    if !ok {
        panic("sliding.AggregateAssoc: invalid timestamp at tree")
    }
    return from
}

// to returns the right bound of the window of t as a timestamp.
func (t *tree[T, D]) to() Timestamp[T] {
    if t.isLeaf() {
        panic("sliding.AggregateAssoc: no timespan at tree")
    }
    to, ok := any(t.data.window.Right).(Timestamp[T])
    if !ok {
        panic("sliding.AggregateAssoc: invalid timestamp at tree")
    }
    return to
}

// children returns the left and the right subtree of t.
func (t *tree[T, D]) children() (*tree[T, D], *tree[T, D]) {
    return t.left, t.right
}


// slider holds the state of AggregateAssoc: the operator, the source of the
// stream elements, one element of look-ahead, and a pool of tree nodes that are
// reused to save allocations.
type slider[TS Timestamp[T], T, D any] struct {
    op   Op[option.Option[D]]
    pull func() (Element[TS, T, D], bool) // next stream element; false if there is none
    peek *Element[TS, T, D]
    pool sync.Pool
}


// get returns a node from the pool; nil if the pool is empty.
func (S *slider[TS, T, D]) get() *tree[T, D] {
    n := S.pool.Get()
    if n == nil {
        return nil
    }

    t, ok := n.(*tree[T, D])
    if !ok {
        panic("sliding.AggregateAssoc: invalid pool object")
    }
    // If the tree has subtrees, put them in the pool.
    t1, t2 := t.children()
    if !t1.isLeaf() {
        S.put(t1)
        t.left = nil
    }
    if !t2.isLeaf() {
        S.put(t2)
        t.right = nil
    }
    return t
}

// put stores the tree in the pool.
func (S *slider[TS, T, D]) put(t *tree[T, D]) {
    // Just put the whole tree in the pool.  Note that if the tree node's data
    // items are on the heap, they will not be garbage collected until the node
    // will be dropped or recycled.
    S.pool.Put(t)
}


// skip discards the stream elements that are before the window w.  It returns
// false if the input channel is closed.
func (S *slider[TS, T, D]) skip(w Window[T]) bool {
    for S.peek == nil || S.peek.Timestamp.Before(w) {
        if elem, ok := S.pull(); !ok {
            return false
        } else {
            S.peek = &elem
        }
    }
    return true
}

// next reads the stream element.
func (S *slider[TS, T, D]) next() {
    if S.peek == nil {
        if elem, ok := S.pull(); !ok {
            S.peek = nil
        } else {
            S.peek = &elem
        }
    }
}

// news reads stream elements from input channel that belong to window w and
// combines them right-to-left into acc. The resulting tree is returned.
func (S *slider[TS, T, D]) news(w Window[T], acc *tree[T, D]) *tree[T, D] {
    // Get get next element.
    S.next()
    if S.peek == nil || S.peek.Timestamp.After(w) {
        // No more stream elements or stream element after the window.
        return acc
    }

    // Element is within the window w.  Add it to the acc tree.
    elem := *S.peek
    S.peek = nil
    return combine(S.get, S.op, singleton(S.get, elem), S.news(w, acc))
}

// reusables folds every maximal subtree of t whose window range lies entirely
// within or after w.Left into acc.  The resulting tree us returned.
func (S *slider[TS, T, D]) reusables(w Window[T], t *tree[T, D], acc *tree[T, D]) *tree[T, D] {
    for !t.isLeaf() {
        if t.to().Before(w) {
            S.put(t)
            break
        }

        if !t.from().Before(w) {
            return combine(S.get, S.op, t, acc)
        }
        if t1, t2 := t.children(); t2.from().Before(w) {
            t.right = leaf[T, D]()
            S.put(t)

            t = t2
        } else {
            t.left, t.right = leaf[T, D](), leaf[T, D]()
            S.put(t)

            acc = combine(S.get, S.op, t2, acc)
            t = t1
        }
    }
    return acc
}

// slide advances the tree t by one window step.  It returns the updated
// tree by aggregating the elements in the window w with the operation op.
func (S *slider[TS, T, D]) slide(w Window[T], t *tree[T, D]) *tree[T, D] {
    if ok := S.skip(w); !ok {
        // There will be no more new elements. However, some of the elements in
        // the tree might still be contained in the window. The values must be
        // aggregated.
        return S.reusables(w, t, leaf[T, D]())
    }
    return S.reusables(w, t, S.news(w, leaf[T, D]()))
}


// The function AggregateAssoc computes the aggregations of stream elements
// within a sliding window for an associative operator.
// - in:  A channel over which the timestamped events x0, x1, x2, ... are
//        received.  The elements are ordered by their timestamps and the
//        stream might be infinite.  AggregateAssoc reads the elements from
//        in only as far as required by the windows seen so far.
// - out: A channel over which results y0, y1, ... are output, where
//            yi = x[li] op x[li+1] op ... op x[ri].
//        Note that the caller/creator is responsible for closing the channel.
// - op:  A binary operator, which is assumed to be associative.
// - z:   The neutral element, which is output if a window does not contain
//        any elements.
// - ws:  A function returning the next window and true, or false when the
//        window sequence is exhausted; the windows must satisfy the following
//        conditions (i.e., windows always move to the right):
//            0 <= l0 <= l1 <= ...  and  0 <= r0 <= r1 <= ...  and  li <= ri.
func AggregateAssoc[TS Timestamp[T], T, D any](in <-chan Element[TS, T, D], out chan<- D, op Op[D], z D, ws NextWindow[T]) {
    S := slider[TS, T, D]{
        pull: func() (Element[TS, T, D], bool) {
            elem, ok := <-in
            return elem, ok
        },
        op:   option.LiftOp(op),
        pool: sync.Pool{
            New: func() any { return nil },
        },
    }
    t := leaf[T, D]()

    for {
        // Get next window.
        w, ok := ws()
        if !ok {
            // No new windows. Terminate.
            return
        }
        // Compute aggregation for window.
        t = S.slide(w, t)
        // Output aggregation.
        if t.isLeaf() {
            out <- z
        } else {
            out <- t.extract()
        }
    }
}
