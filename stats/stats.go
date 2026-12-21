package stats


// Arith describes the arithmetic on a numeric type T. Implementations must
// be pure: they must not modify their arguments and must return values that
// are never mutated later, because buffered stream elements are shared
// between windows. Quo is only ever called with a positive divisor.
type Arith[T any] interface {
    FromInt(n int) T
    Add(a, b T) T
    Sub(a, b T) T
    Mul(a, b T) T
    Quo(a, b T) T
    Cmp(a, b T) int // -1, 0, +1
}

// Agg is the window aggregate D: the number of elements, their mean, and M2,
// the sum of squared deviations from the mean. It is a plain value type, so
// it can be sent on the out channel safely. The zero value is the empty
// aggregate and the neutral element of Combine; pass it as z. For an empty
// Agg, mean and m2 are never read, so a nil *big.Float or *big.Rat is fine.
type Agg[T any] struct {
    N    int
    mean T
    m2   T
}

// Mean returns the average and false if the window is empty.
func (a Agg[T]) Mean() (T, bool) { return a.mean, a.N > 0 }

// Ops bundles op and inv with the arithmetic they use. Pass ops.Combine and
// ops.Remove to AggregateInv, and ops.Combine to AggregateAssoc.
type Ops[T any] struct {
    f Arith[T]
}

// NewOps returns Ops that compute with f.
func NewOps[T any](f Arith[T]) Ops[T] { return Ops[T]{f: f} }

// Single lifts one data item to an Agg. Use it for Element.Data.
func (o Ops[T]) Single(x T) Agg[T] {
    return Agg[T]{N: 1, mean: x, m2: o.f.FromInt(0)}
}

// Combine is op. It merges two summaries (Chan et al.). It is associative
// (exactly for exact types, up to rounding otherwise) with Agg[T]{} as
// neutral element, so it is valid for AggregateInv and AggregateAssoc.
func (o Ops[T]) Combine(a, b Agg[T]) Agg[T] {
    if a.N == 0 {
        return b
    }
    if b.N == 0 {
        return a
    }
    f := o.f
    n := a.N + b.N
    na, nb, nn := f.FromInt(a.N), f.FromInt(b.N), f.FromInt(n)
    d := f.Sub(b.mean, a.mean)
    mean := f.Add(a.mean, f.Quo(f.Mul(d, nb), nn))
    cross := f.Quo(f.Mul(f.Mul(d, d), f.Mul(na, nb)), nn)
    return Agg[T]{N: n, mean: mean, m2: f.Add(f.Add(a.m2, b.m2), cross)}
}

// Remove is inv: it removes b from a, where b must be contained in a.
// Only AggregateInv needs it.
func (o Ops[T]) Remove(a, b Agg[T]) Agg[T] {
    if b.N == 0 {
        return a
    }
    n := a.N - b.N
    if n <= 0 {
        return Agg[T]{}
    }
    f := o.f
    na, nb, nn := f.FromInt(a.N), f.FromInt(b.N), f.FromInt(n)
    mean := f.Quo(f.Sub(f.Mul(na, a.mean), f.Mul(nb, b.mean)), nn)
    d := f.Sub(b.mean, mean)
    cross := f.Quo(f.Mul(f.Mul(d, d), f.Mul(nn, nb)), na)
    m2 := f.Sub(f.Sub(a.m2, b.m2), cross)
    // Clamp: rounding can push M2 slightly below zero (no-op for exact types).
    if zero := f.FromInt(0); f.Cmp(m2, zero) < 0 {
        m2 = zero
    }
    return Agg[T]{N: n, mean: mean, m2: m2}
}

// Variance returns the population variance (divisor N) and false if the
// window is empty.
func (o Ops[T]) Variance(a Agg[T]) (T, bool) {
    if a.N == 0 {
        var z T
        return z, false
    }
    return o.f.Quo(a.m2, o.f.FromInt(a.N)), true
}

// SampleVariance returns the sample variance (divisor N-1) and false if the
// window has fewer than two elements.
func (o Ops[T]) SampleVariance(a Agg[T]) (T, bool) {
    if a.N < 2 {
        var z T
        return z, false
    }
    return o.f.Quo(a.m2, o.f.FromInt(a.N-1)), true
}

// StdDev returns the population standard deviation, computed with sqrt.
func (o Ops[T]) StdDev(a Agg[T], sqrt func(T) T) (T, bool) {
    v, ok := o.Variance(a)
    if !ok {
        return v, false
    }
    return sqrt(v), true
}

// SampleStdDev returns the sample standard deviation, computed with sqrt.
func (o Ops[T]) SampleStdDev(a Agg[T], sqrt func(T) T) (T, bool) {
    v, ok := o.SampleVariance(a)
    if !ok {
        return v, false
    }
    return sqrt(v), true
}
