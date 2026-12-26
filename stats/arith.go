package stats

import (
    "math/big"
)


// Compile-time checks that the arithmetics implement Arith.
var (
    _ Arith[float64]    = Float64{}
    _ Arith[*big.Float] = BigFloat{}
    _ Arith[*big.Rat]   = BigRat{}
)

// Float64 is the arithmetic of float64. For other built-in types, such as
// float32, write the same six methods.
type Float64 struct{}

// FromInt returns n as a float64.
func (Float64) FromInt(n int) float64    { return float64(n) }
// Add returns a+b.
func (Float64) Add(a, b float64) float64 { return a + b }
// Sub returns a-b.
func (Float64) Sub(a, b float64) float64 { return a - b }
// Mul returns a*b.
func (Float64) Mul(a, b float64) float64 { return a * b }
// Quo returns a/b.
func (Float64) Quo(a, b float64) float64 { return a / b }
// Cmp compares a and b (-1, 0, +1).  Unlike cmp.Compare it treats NaN as
// unordered: a comparison with NaN yields 0.
func (Float64) Cmp(a, b float64) int {
    switch {
    case a < b:
        return -1
    case a > b:
        return 1
    }
    return 0
}

// BigFloat is the arithmetic of *big.Float with a fixed precision in bits.
// Prec must be greater than 0 (for example 128). Every result is a new value.
type BigFloat struct{ Prec uint }

// fresh returns a new zero *big.Float with the precision f.Prec.
func (f BigFloat) fresh() *big.Float { return new(big.Float).SetPrec(f.Prec) }

// FromInt returns n as a new *big.Float.
func (f BigFloat) FromInt(n int) *big.Float      { return f.fresh().SetInt64(int64(n)) }
// Add returns a+b as a new value.
func (f BigFloat) Add(a, b *big.Float) *big.Float { return f.fresh().Add(a, b) }
// Sub returns a-b as a new value.
func (f BigFloat) Sub(a, b *big.Float) *big.Float { return f.fresh().Sub(a, b) }
// Mul returns a*b as a new value.
func (f BigFloat) Mul(a, b *big.Float) *big.Float { return f.fresh().Mul(a, b) }
// Quo returns a/b as a new value.
func (f BigFloat) Quo(a, b *big.Float) *big.Float { return f.fresh().Quo(a, b) }
// Cmp compares a and b.
func (f BigFloat) Cmp(a, b *big.Float) int        { return a.Cmp(b) }

// Sqrt can be passed to Ops.StdDev. The argument must not be negative.
func (f BigFloat) Sqrt(a *big.Float) *big.Float { return f.fresh().Sqrt(a) }

// BigRat is the exact arithmetic of *big.Rat. Results are exact, so there is
// no rounding and no drift, and AggregateInv and AggregateAssoc agree
// exactly. Every result is a new value.
type BigRat struct{}

// FromInt returns n as a new *big.Rat.
func (BigRat) FromInt(n int) *big.Rat       { return new(big.Rat).SetInt64(int64(n)) }
// Add returns a+b as a new value.
func (BigRat) Add(a, b *big.Rat) *big.Rat   { return new(big.Rat).Add(a, b) }
// Sub returns a-b as a new value.
func (BigRat) Sub(a, b *big.Rat) *big.Rat   { return new(big.Rat).Sub(a, b) }
// Mul returns a*b as a new value.
func (BigRat) Mul(a, b *big.Rat) *big.Rat   { return new(big.Rat).Mul(a, b) }
// Quo returns a/b as a new value.  b must not be zero.
func (BigRat) Quo(a, b *big.Rat) *big.Rat   { return new(big.Rat).Quo(a, b) }
// Cmp compares a and b.
func (BigRat) Cmp(a, b *big.Rat) int        { return a.Cmp(b) }
