package median

import (
    "cmp"
)


// heap is a binary heap without interface boxing. It is a max-heap if max is
// set and a min-heap otherwise.
type heap[T cmp.Ordered] struct {
    a   []T
    max bool
}

func (h *heap[T]) less(x, y T) bool {
    if h.max {
        return x > y
    }
    return x < y
}

func (h *heap[T]) len() int { return len(h.a) }
func (h *heap[T]) top() T   { return h.a[0] }

func (h *heap[T]) push(x T) {
    h.a = append(h.a, x)
    i := len(h.a) - 1
    for i > 0 {
        p := (i - 1) / 2
        if !h.less(h.a[i], h.a[p]) {
            break
        }
        h.a[p], h.a[i] = h.a[i], h.a[p]
        i = p
    }
}

func (h *heap[T]) pop() T {
    top := h.a[0]
    n := len(h.a) - 1
    h.a[0] = h.a[n]
    h.a = h.a[:n]
    h.down(0)
    return top
}

func (h *heap[T]) down(i int) {
    n := len(h.a)
    for {
        c := 2*i + 1
        if c >= n {
            return
        }
        if r := c + 1; r < n && h.less(h.a[r], h.a[c]) {
            c = r
        }
        if !h.less(h.a[c], h.a[i]) {
            return
        }
        h.a[i], h.a[c] = h.a[c], h.a[i]
        i = c
    }
}

func (h *heap[T]) heapify() {
    for i := len(h.a)/2 - 1; i >= 0; i-- {
        h.down(i)
    }
}

// state is the mutable two-heap multiset: lo is a max-heap holding the lower
// half, hi a min-heap holding the upper half.
// Invariants: max(lo) <= min(hi); nlo == nhi or nlo == nhi+1; the tops of
// both heaps are live (not lazily deleted).
type state[T cmp.Ordered] struct {
    lo, hi   heap[T]
    nlo, nhi int       // live counts
    dead     map[T]int // value -> pending lazy deletions
    stale    int       // total pending deletions
    mid      func(lo, hi T) T
}

func newState[T cmp.Ordered](mid func(lo, hi T) T) *state[T] {
    return &state[T]{
        lo:   heap[T]{max: true},
        dead: make(map[T]int),
        mid:  mid,
    }
}

func (s *state[T]) consume(v T) {
    if s.dead[v]--; s.dead[v] == 0 {
        delete(s.dead, v)
    }
    s.stale--
}

func (s *state[T]) pruneLo() {
    for s.stale > 0 && s.lo.len() > 0 && s.dead[s.lo.top()] > 0 {
        s.consume(s.lo.pop())
    }
}

func (s *state[T]) pruneHi() {
    for s.stale > 0 && s.hi.len() > 0 && s.dead[s.hi.top()] > 0 {
        s.consume(s.hi.pop())
    }
}

func (s *state[T]) rebalance() {
    for s.nlo > s.nhi+1 {
        s.hi.push(s.lo.pop())
        s.nlo--
        s.nhi++
        s.pruneLo()
    }
    for s.nlo < s.nhi {
        s.lo.push(s.hi.pop())
        s.nhi--
        s.nlo++
        s.pruneHi()
    }
}

func (s *state[T]) add(x T) {
    if s.nlo == 0 || x <= s.lo.top() {
        s.lo.push(x)
        s.nlo++
    } else {
        s.hi.push(x)
        s.nhi++
    }
    s.rebalance()
}

// remove deletes one occurrence of x, which must be present.
func (s *state[T]) remove(x T) {
    s.dead[x]++
    s.stale++
    if x <= s.lo.top() {
        s.nlo--
        if x == s.lo.top() {
            s.pruneLo()
        }
    } else {
        s.nhi--
        if x == s.hi.top() {
            s.pruneHi()
        }
    }
    s.rebalance()
    if s.stale > 32 && s.stale > s.nlo+s.nhi {
        s.compact()
    }
}

// compact physically drops all stale entries in O(size). It runs only when
// stale entries outnumber live ones, so it is amortized O(1) per removal and
// bounds memory to O(window size) on unbounded streams.
func (s *state[T]) compact() {
    filter := func(h *heap[T]) {
        out := h.a[:0]
        for _, v := range h.a {
            if s.dead[v] > 0 {
                s.dead[v]--
                continue
            }
            out = append(out, v)
        }
        h.a = out
        h.heapify()
    }
    filter(&s.lo)
    filter(&s.hi)
    clear(s.dead)
    s.stale = 0
    // Equal values may have been dropped from the "other" heap, so
    // recompute the counts from the physical sizes and rebalance.
    s.nlo, s.nhi = s.lo.len(), s.hi.len()
    s.rebalance()
}

// Agg is the window aggregate D. It is a value type: Median and N are a
// snapshot that is safe to read after it has been sent on the out channel.
// The heap state is private to the running aggregate inside AggregateInv;
// buffered elements (st == nil) are never mutated.
type Agg[T cmp.Ordered] struct {
    Median T   // valid if N > 0
    N      int // number of elements in the window
    st     *state[T]
}

// Single lifts one data item to an Agg. Use it for Element.Data.
// The zero value Agg[T]{} is the empty aggregate; pass it as z.
func Single[T cmp.Ordered](x T) Agg[T] { return Agg[T]{Median: x, N: 1} }

// Ops bundles op and inv with the function that combines the two middle
// elements of an even-sized window.
type Ops[T cmp.Ordered] struct {
    mid func(lo, hi T) T
}

// NewOps returns Ops that use mid for even-sized windows. mid is only called
// with lo <= hi.
func NewOps[T cmp.Ordered](mid func(lo, hi T) T) Ops[T] {
    return Ops[T]{mid: mid}
}

// Lower and Upper are ready-made mid functions that pick the lower or the
// upper of the two middle elements. They work for any ordered type.
func Lower[T cmp.Ordered](lo, hi T) T { return lo }
func Upper[T cmp.Ordered](lo, hi T) T { return hi }

func (o Ops[T]) promote(a Agg[T]) Agg[T] {
    s := newState(o.mid)
    if a.N == 1 {
        s.add(a.Median)
    }
    a.st = s
    return a
}

func refresh[T cmp.Ordered](a Agg[T]) Agg[T] {
    s := a.st
    a.N = s.nlo + s.nhi
    switch {
    case a.N == 0:
        var zero T
        a.Median = zero
    case a.N%2 == 1:
        a.Median = s.lo.top()
    default:
        a.Median = s.mid(s.lo.top(), s.hi.top())
    }
    return a
}

// Combine is op. b must be a single element (as AggregateInv guarantees).
func (o Ops[T]) Combine(a, b Agg[T]) Agg[T] {
    if a.st == nil {
        if a.N == 0 {
            return b
        }
        a = o.promote(a)
    }
    a.st.add(b.Median)
    return refresh(a)
}

// Remove is inv. b must be a single element that is currently in a.
func (o Ops[T]) Remove(a, b Agg[T]) Agg[T] {
    if a.st == nil {
        return Agg[T]{} // a was a single element, and b is that element
    }
    a.st.remove(b.Median)
    return refresh(a)
}
