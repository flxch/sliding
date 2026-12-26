package median

import (
    "cmp"
    "math/big"
)


// Ordered is the Order of every cmp.Ordered type. It uses cmp.Compare, which
// orders NaN before all other floats and equal to itself, so NaN is handled
// consistently.
type Ordered[T cmp.Ordered] struct{}

// Cmp compares a and b with cmp.Compare.
func (Ordered[T]) Cmp(a, b T) int { return cmp.Compare(a, b) }

// Orders and mid functions for the math/big types.
type (
    BigInt   struct{}
    BigFloat struct{}
    BigRat   struct{}
)

// Cmp methods of BigInt, BigFloat and BigRat compare with the Cmp method of the
// math/big type.
func (BigInt) Cmp(a, b *big.Int) int     { return a.Cmp(b) }
func (BigFloat) Cmp(a, b *big.Float) int { return a.Cmp(b) }
func (BigRat) Cmp(a, b *big.Rat) int     { return a.Cmp(b) }

// BigRatMid returns the exact average of lo and hi.
func BigRatMid(lo, hi *big.Rat) *big.Rat {
    s := new(big.Rat).Add(lo, hi)
    return s.Quo(s, big.NewRat(2, 1))
}

// BigIntMid returns the average of lo and hi, rounded down.
func BigIntMid(lo, hi *big.Int) *big.Int {
    return new(big.Int).Rsh(new(big.Int).Add(lo, hi), 1)
}

// BigFloatMid returns a mid function averaging with the given precision.
func BigFloatMid(prec uint) func(lo, hi *big.Float) *big.Float {
    return func(lo, hi *big.Float) *big.Float {
        s := new(big.Float).SetPrec(prec).Add(lo, hi)
        return new(big.Float).SetPrec(prec).SetMantExp(s, -1) // s / 2
    }
}
