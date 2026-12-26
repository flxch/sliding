package stage_test

import (
	"context"
	"testing"

	"github.com/flxch/pipeline"
	"github.com/flxch/sliding"
	"github.com/flxch/sliding/stage"
)

func benchElems(n int) []el {
	elems := make([]el, n)
	for i := range elems {
		elems[i] = mk(uint64(i+1), i%7+1)
	}
	return elems
}

// benchStage measures a whole pipeline source -> aggregation -> sink over b.N
// elements.  Windows have size 100 and step 10.
func benchStage(b *testing.B, add func(p *pipeline.Pipeline, in pipeline.Stream[el], ws sliding.NextWindow[tc]) pipeline.Stream[stage.Result[tc, int]]) {
	elems := benchElems(b.N)
	b.ReportAllocs()
	b.ResetTimer()
	p := pipeline.New(pipeline.WithBufferSize(64))
	src := p.AddSource("src", source(elems))
	p.AddSink("sink", add(p, src, windows(1, 100, 10, -1)), func(context.Context, stage.Result[tc, int]) error { return nil })
	if err := p.Start(context.Background()); err != nil {
		b.Fatal(err)
	}
	if err := p.Wait(); err != nil {
		b.Fatal(err)
	}
}

func BenchmarkStageAggregate(b *testing.B) {
	benchStage(b, func(p *pipeline.Pipeline, in pipeline.Stream[el], ws sliding.NextWindow[tc]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, benchSum, 0, ws)
	})
}

func BenchmarkStageAggregateAssoc(b *testing.B) {
	benchStage(b, func(p *pipeline.Pipeline, in pipeline.Stream[el], ws sliding.NextWindow[tc]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.AggregateAssoc(p, "agg", in, benchSum, 0, ws)
	})
}

func BenchmarkStageAggregateInv(b *testing.B) {
	benchStage(b, func(p *pipeline.Pipeline, in pipeline.Stream[el], ws sliding.NextWindow[tc]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.AggregateInv(p, "agg", in, benchSum, func(a, b int) int { return a - b }, 0, ws)
	})
}

func benchSum(a, b int) int { return a + b }
