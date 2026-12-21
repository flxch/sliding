package stats

import (
    "math/big"
)


var (
    _ Arith[float64]    = Float64{}
    _ Arith[*big.Float] = BigFloat{}
    _ Arith[*big.Rat]   = BigRat{}
)

// Float64 is the arithmetic of float64. For other built-in types, such as
// float32, write the same six methods.
type Float64 struct{}

func (Float64) FromInt(n int) float64    { return float64(n) }
func (Float64) Add(a, b float64) float64 { return a + b }
func (Float64) Sub(a, b float64) float64 { return a - b }
func (Float64) Mul(a, b float64) float64 { return a * b }
func (Float64) Quo(a, b float64) float64 { return a / b }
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

func (f BigFloat) fresh() *big.Float { return new(big.Float).SetPrec(f.Prec) }

func (f BigFloat) FromInt(n int) *big.Float      { return f.fresh().SetInt64(int64(n)) }
func (f BigFloat) Add(a, b *big.Float) *big.Float { return f.fresh().Add(a, b) }
func (f BigFloat) Sub(a, b *big.Float) *big.Float { return f.fresh().Sub(a, b) }
func (f BigFloat) Mul(a, b *big.Float) *big.Float { return f.fresh().Mul(a, b) }
func (f BigFloat) Quo(a, b *big.Float) *big.Float { return f.fresh().Quo(a, b) }
func (f BigFloat) Cmp(a, b *big.Float) int        { return a.Cmp(b) }

// Sqrt can be passed to Ops.StdDev. The argument must not be negative.
func (f BigFloat) Sqrt(a *big.Float) *big.Float { return f.fresh().Sqrt(a) }

// BigRat is the exact arithmetic of *big.Rat. Results are exact, so there is
// no rounding and no drift, and AggregateInv and AggregateAssoc agree
// exactly. Every result is a new value.
type BigRat struct{}

func (BigRat) FromInt(n int) *big.Rat       { return new(big.Rat).SetInt64(int64(n)) }
func (BigRat) Add(a, b *big.Rat) *big.Rat   { return new(big.Rat).Add(a, b) }
func (BigRat) Sub(a, b *big.Rat) *big.Rat   { return new(big.Rat).Sub(a, b) }
func (BigRat) Mul(a, b *big.Rat) *big.Rat   { return new(big.Rat).Mul(a, b) }
func (BigRat) Quo(a, b *big.Rat) *big.Rat   { return new(big.Rat).Quo(a, b) }
func (BigRat) Cmp(a, b *big.Rat) int        { return a.Cmp(b) }
