package median


// Order compares two values of type T. Cmp returns a negative number if
// a < b, zero if a and b are equal, and a positive number if a > b. It must
// be a consistent total order and must not modify its arguments. Values that
// compare equal are treated as interchangeable.
type Order[T any] interface {
    Cmp(a, b T) int
}

// OrderFunc adapts a function to the Order interface.
type OrderFunc[T any] func(a, b T) int

// Cmp calls f.
func (f OrderFunc[T]) Cmp(a, b T) int { return f(a, b) }

// heap is a binary heap without interface boxing of elements. It is a
// max-heap if max is set and a min-heap otherwise.
type heap[T any] struct {
    a   []T
    ord Order[T]
    max bool
}

// less reports whether x belongs nearer to the top than y.
func (h *heap[T]) less(x, y T) bool {
    c := h.ord.Cmp(x, y)
    if h.max {
        return c > 0
    }
    return c < 0
}

// len returns the number of elements; top returns the top element, which must
// exist.
func (h *heap[T]) len() int { return len(h.a) }
func (h *heap[T]) top() T   { return h.a[0] }

// push adds x and restores the heap order by moving it up.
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

// pop removes and returns the top element.
func (h *heap[T]) pop() T {
    top := h.a[0]
    n := len(h.a) - 1
    h.a[0] = h.a[n]
    var zero T
    h.a[n] = zero // do not retain pointers
    h.a = h.a[:n]
    h.down(0)
    return top
}

// down moves the element at index i down until the heap order holds again.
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

// state is the mutable two-heap multiset: lo is a max-heap holding the lower
// half, hi a min-heap holding the upper half. dlo and dhi hold the values
// whose removal is still pending in lo and hi, ordered like their main heap.
// Invariants: max(lo) <= min(hi); nlo == nhi or nlo == nhi+1; every pending
// deletion is contained in its main heap; the tops of lo and hi are live.
type state[T any] struct {
    ord      Order[T]
    mid      func(lo, hi T) T
    lo, hi   heap[T]
    dlo, dhi heap[T]
    nlo, nhi int // live counts
}

// newState returns an empty state that orders values with ord and averages the
// two middle values of an even-sized window with mid.
func newState[T any](ord Order[T], mid func(lo, hi T) T) *state[T] {
    return &state[T]{
        ord: ord,
        mid: mid,
        lo:  heap[T]{ord: ord, max: true},
        hi:  heap[T]{ord: ord},
        dlo: heap[T]{ord: ord, max: true},
        dhi: heap[T]{ord: ord},
    }
}

// prune discards the tops of h and d while they are equal, that is, while
// the top of h is a value whose removal is pending.
func (s *state[T]) prune(h, d *heap[T]) {
    for d.len() > 0 && h.len() > 0 && s.ord.Cmp(h.top(), d.top()) == 0 {
        h.pop()
        d.pop()
    }
}

// rebalance moves live elements between the heaps until the sizes satisfy the
// invariant (nlo == nhi or nlo == nhi+1).
func (s *state[T]) rebalance() {
    for s.nlo > s.nhi+1 {
        s.hi.push(s.lo.pop())
        s.nlo--
        s.nhi++
        s.prune(&s.lo, &s.dlo)
    }
    for s.nlo < s.nhi {
        s.lo.push(s.hi.pop())
        s.nhi--
        s.nlo++
        s.prune(&s.hi, &s.dhi)
    }
}

// add inserts x into the lower or upper half and rebalances.
func (s *state[T]) add(x T) {
    if s.nlo == 0 || s.ord.Cmp(x, s.lo.top()) <= 0 {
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
    if s.ord.Cmp(x, s.lo.top()) <= 0 {
        s.dlo.push(x)
        s.nlo--
        s.prune(&s.lo, &s.dlo)
    } else {
        s.dhi.push(x)
        s.nhi--
        s.prune(&s.hi, &s.dhi)
    }
    s.rebalance()
    if stale := s.dlo.len() + s.dhi.len(); stale > 32 && stale > s.nlo+s.nhi {
        s.compact()
    }
}

// compact physically drops all pending deletions. Popping a heap yields its
// elements in order, so merging it with the deletion heap is a single pass,
// and the result is already a valid heap. It runs only when stale entries
// outnumber live ones, so it costs O(log n) amortized per removal and keeps
// memory at O(window size) on unbounded streams.
func (s *state[T]) compact() {
    squeeze := func(h, d *heap[T]) {
        out := make([]T, 0, h.len()-d.len())
        for h.len() > 0 {
            x := h.pop()
            if d.len() > 0 && s.ord.Cmp(x, d.top()) == 0 {
                d.pop()
                continue
            }
            out = append(out, x)
        }
        h.a, d.a = out, nil
    }
    squeeze(&s.lo, &s.dlo)
    squeeze(&s.hi, &s.dhi)
}

// Agg is the window aggregate D. It is a value type: Median and N are a
// snapshot that is safe to read after it has been sent on the out channel.
// The heap state is private to the running aggregate inside AggregateInv;
// buffered elements (st == nil) are never mutated.
type Agg[T any] struct {
    Median T   // valid if N > 0
    N      int // number of elements in the window
    st     *state[T]
}

// Single lifts one data item to an Agg. Use it for Element.Data.
// The zero value Agg[T]{} is the empty aggregate; pass it as z.
func Single[T any](x T) Agg[T] { return Agg[T]{Median: x, N: 1} }

// Ops bundles op and inv with the order of the data and the function that
// combines the two middle elements of an even-sized window.
type Ops[T any] struct {
    ord Order[T]
    mid func(lo, hi T) T
}

// NewOps returns Ops that order values with ord and use mid for even-sized
// windows. mid is only called with lo <= hi and must not modify its
// arguments.
func NewOps[T any](ord Order[T], mid func(lo, hi T) T) Ops[T] {
    return Ops[T]{ord: ord, mid: mid}
}

// Lower and Upper pick the lower or the upper of the two middle elements.
func Lower[T any](lo, hi T) T { return lo }

// Upper picks the upper of the two middle elements (see Lower).
func Upper[T any](lo, hi T) T { return hi }

// refresh updates the cached size N and Median of a from its heaps.
func refresh[T any](a Agg[T]) Agg[T] {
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
        s := newState(o.ord, o.mid)
        s.add(a.Median)
        a.st = s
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
