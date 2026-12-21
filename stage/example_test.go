package stage_test

import (
	"context"
	"fmt"

	"github.com/flxch/pipeline"
	"github.com/flxch/sliding"
	"github.com/flxch/sliding/stage"
)

// This example sums up every three consecutive numbers of a stream with
// AggregateInv.  The numbers are stamped with a counter.  The window generator
// is unbounded: after the input has ended, the stage outputs the windows up to
// the last element (the last two windows are partial) and then terminates.
func ExampleAggregateInv() {
	type counter = sliding.TimestampCounter

	p := pipeline.New()

	numbers := p.AddSource("numbers", func(_ context.Context, emit func(int) error) error {
		for n := 1; n <= 6; n++ {
			if err := emit(n); err != nil {
				return err
			}
		}
		return nil
	})

	// Timestamps 1, 2, 3, ...  (The stage function is called sequentially, so
	// it may count.)
	i := uint64(0)
	stamped := stage.Stamp(p, "stamp", numbers, func(n int) (counter, int) {
		i++
		return sliding.NewTimestampCounter(i), n
	})

	// Windows [1,3], [2,4], [3,5], ... without end.
	l := uint64(0)
	windows := func() (sliding.Window[counter], bool) {
		l++
		return sliding.Window[counter]{
			Left:  sliding.NewTimestampCounter(l),
			Right: sliding.NewTimestampCounter(l + 2),
		}, true
	}

	sums := stage.AggregateInv(p, "sum", stamped,
		func(a, b int) int { return a + b }, // op
		func(a, b int) int { return a - b }, // inverse of op
		0, windows)

	p.AddSink("print", sums, func(_ context.Context, r stage.Result[counter, int]) error {
		fmt.Printf("[%d,%d] %d\n", r.Window.Left.ToInt(), r.Window.Right.ToInt(), r.Value)
		return nil
	})

	if err := p.Start(context.Background()); err != nil {
		panic(err)
	}
	if err := p.Wait(); err != nil {
		panic(err)
	}

	// Output:
	// [1,3] 6
	// [2,4] 9
	// [3,5] 12
	// [4,6] 15
	// [5,7] 11
	// [6,8] 6
}
