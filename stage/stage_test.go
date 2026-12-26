package stage_test

import (
	"math/rand"
	"context"
	"errors"
	"slices"
	"sync/atomic"
	"testing"
	"time"

	"github.com/flxch/pipeline"
	"github.com/flxch/sliding"
	"github.com/flxch/sliding/stage"
)

type tc = sliding.TimestampCounter
type el = sliding.Element[tc, tc, int]

func mk(ts uint64, v int) el { return el{Timestamp: sliding.NewTimestampCounter(ts), Data: v} }

// windows returns a window generator for the windows [l, l+size-1] with
// l = left, left+step, ..., count windows in total (unbounded if count < 0).
func windows(left, size, step uint64, count int) sliding.NextWindow[tc] {
	i := 0
	return func() (sliding.Window[tc], bool) {
		if count >= 0 && i >= count {
			return sliding.Window[tc]{}, false
		}
		l := left + uint64(i)*step
		i++
		return sliding.Window[tc]{Left: sliding.NewTimestampCounter(l), Right: sliding.NewTimestampCounter(l + size - 1)}, true
	}
}

func wait(t *testing.T, p *pipeline.Pipeline) error {
	t.Helper()
	ch := make(chan error, 1)
	go func() { ch <- p.Wait() }()
	select {
	case err := <-ch:
		return err
	case <-time.After(5 * time.Second):
		t.Fatal("Wait timed out")
		return nil
	}
}

func start(t *testing.T, p *pipeline.Pipeline) {
	t.Helper()
	if err := p.Start(context.Background()); err != nil {
		t.Fatal(err)
	}
}

func source(elems []el) pipeline.SourceFunc[el] {
	return func(_ context.Context, emit func(el) error) error {
		for _, e := range elems {
			if err := emit(e); err != nil {
				return err
			}
		}
		return nil
	}
}

func forever(emitted *atomic.Int64) pipeline.SourceFunc[el] {
	return func(ctx context.Context, emit func(el) error) error {
		for i := uint64(1); ; i++ {
			if ctx.Err() != nil {
				return ctx.Err()
			}
			if err := emit(mk(i, 1)); err != nil {
				return err
			}
			emitted.Add(1)
		}
	}
}

func collect[T any](p *pipeline.Pipeline, name string, in pipeline.Stream[T]) *[]T {
	var got []T
	p.AddSink(name, in, func(_ context.Context, v T) error {
		got = append(got, v)
		return nil
	})
	return &got
}

// runStage runs a pipeline source -> map -> stage -> sink to completion.
func runStage[R any](t *testing.T, elems []el, add func(*pipeline.Pipeline, pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, R]]) []stage.Result[tc, R] {
	t.Helper()
	p := pipeline.New(pipeline.WithBufferSize(0))
	src := p.AddSource("src", source(elems))
	id := p.AddMap("id", src, func(_ context.Context, e el) (el, error) { return e, nil })
	got := collect(p, "sink", add(p, id))
	start(t, p)
	if err := wait(t, p); err != nil {
		t.Fatal(err)
	}
	return *got
}

// direct runs a sliding algorithm directly on the elements.
func direct[R any](elems []el, algo func(<-chan el, chan<- R)) []R {
	in := make(chan el, len(elems))
	for _, e := range elems {
		in <- e
	}
	close(in)
	out := make(chan R)
	go func() {
		algo(in, out)
		close(out)
	}()
	var res []R
	for v := range out {
		res = append(res, v)
	}
	return res
}

func TestMatchesSliding(t *testing.T) {
	// Elements with gaps in the timestamps: 1 2 4 5 7 8 10 11 ...
	var elems []el
	for i := 0; i < 40; i++ {
		elems = append(elems, mk(uint64(i+1+i/2), i+1))
	}
	configs := map[string]func() sliding.NextWindow[tc]{
		"sliding":  func() sliding.NextWindow[tc] { return windows(1, 6, 2, 12) },
		"tumbling": func() sliding.NextWindow[tc] { return windows(1, 4, 4, 10) },
		"wide":     func() sliding.NextWindow[tc] { return windows(3, 20, 1, 25) },
		"sparse":   func() sliding.NextWindow[tc] { return windows(2, 2, 5, 12) },
	}
	add := func(a, b int) int { return a + b }
	sub := func(a, b int) int { return a - b }
	foldl := func(r, d int) int { return r*10 + d%10 }
	foldr := func(d, r int) int { return r*10 + d%10 }

	for cname, mkws := range configs {
		var wantWindows []sliding.Window[tc]
		for ws := mkws(); ; {
			w, ok := ws()
			if !ok {
				break
			}
			wantWindows = append(wantWindows, w)
		}
		check := func(name string, got []stage.Result[tc, int], want []int) {
			t.Helper()
			if len(got) != len(want) || len(got) != len(wantWindows) {
				t.Errorf("%s/%s: got %d results, want %d", cname, name, len(got), len(want))
				return
			}
			for i := range got {
				if got[i].Value != want[i] || got[i].Window != wantWindows[i] {
					t.Errorf("%s/%s: result %d = %+v, want value %d and window %+v", cname, name, i, got[i], want[i], wantWindows[i])
					return
				}
			}
		}
		check("Aggregate",
			runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
				return stage.Aggregate(p, "agg", in, add, 0, mkws())
			}),
			direct(elems, func(in <-chan el, out chan<- int) { sliding.Aggregate(in, out, add, 0, mkws()) }))
		check("AggregateAssoc",
			runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
				return stage.AggregateAssoc(p, "agg", in, add, 0, mkws())
			}),
			direct(elems, func(in <-chan el, out chan<- int) { sliding.AggregateAssoc(in, out, add, 0, mkws()) }))
		check("AggregateInv",
			runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
				return stage.AggregateInv(p, "agg", in, add, sub, 0, mkws())
			}),
			direct(elems, func(in <-chan el, out chan<- int) { sliding.AggregateInv(in, out, add, sub, 0, mkws()) }))
		check("AggregateFoldl",
			runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
				return stage.AggregateFoldl(p, "agg", in, foldl, 0, mkws())
			}),
			direct(elems, func(in <-chan el, out chan<- int) { sliding.AggregateFoldl(in, out, foldl, 0, mkws()) }))
		check("AggregateFoldr",
			runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
				return stage.AggregateFoldr(p, "agg", in, foldr, 0, mkws())
			}),
			direct(elems, func(in <-chan el, out chan<- int) { sliding.AggregateFoldr(in, out, foldr, 0, mkws()) }))
	}
}

func values(rs []stage.Result[tc, int]) []int {
	var vs []int
	for _, r := range rs {
		vs = append(vs, r.Value)
	}
	return vs
}

// With an unbounded window generator, the stage ends after the last window
// that starts at or before the last element.
func TestUnboundedWindowsEndWithInput(t *testing.T) {
	var elems []el
	for i := uint64(1); i <= 10; i++ {
		elems = append(elems, mk(i, 1))
	}
	add := func(a, b int) int { return a + b }
	sub := func(a, b int) int { return a - b }
	want := []int{3, 3, 3, 3, 3, 3, 3, 3, 2, 1} // windows [1,3] ... [10,12]
	adders := map[string]func(*pipeline.Pipeline, pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]]{
		"Aggregate": func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
			return stage.Aggregate(p, "agg", in, add, 0, windows(1, 3, 1, -1))
		},
		"AggregateAssoc": func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
			return stage.AggregateAssoc(p, "agg", in, add, 0, windows(1, 3, 1, -1))
		},
		"AggregateInv": func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
			return stage.AggregateInv(p, "agg", in, add, sub, 0, windows(1, 3, 1, -1))
		},
	}
	for name, add := range adders {
		t.Run(name, func(t *testing.T) {
			if got := values(runStage(t, elems, add)); !slices.Equal(got, want) {
				t.Fatalf("got %v, want %v", got, want)
			}
		})
	}
}

func TestEmptyInput(t *testing.T) {
	got := runStage(t, nil, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, func(a, b int) int { return a + b }, 0, windows(1, 3, 1, -1))
	})
	if len(got) != 0 {
		t.Fatalf("got %v, want no results", got)
	}
}

// Windows after the last element are not output, even if the generator is finite.
func TestTrailingWindowsAreDropped(t *testing.T) {
	got := runStage(t, []el{mk(1, 1), mk(2, 1), mk(3, 1)}, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, func(a, b int) int { return a + b }, 0, windows(1, 2, 2, 10))
	})
	if want := []int{2, 1}; !slices.Equal(values(got), want) { // [1,2] and [3,4]; not [5,6], ...
		t.Fatalf("got %v, want %v", values(got), want)
	}
}

func TestGapsYieldNeutralElement(t *testing.T) {
	got := runStage(t, []el{mk(1, 1), mk(10, 5)}, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, func(a, b int) int { return a + b }, -1, windows(1, 2, 2, -1))
	})
	if want := []int{1, -1, -1, -1, 5}; !slices.Equal(values(got), want) {
		t.Fatalf("got %v, want %v", values(got), want)
	}
}

// If the windows end before the input, the stage discards the rest of the input
// instead of blocking the upstream stages.
func TestFiniteWindowsDrainInput(t *testing.T) {
	var elems []el
	for i := uint64(1); i <= 1000; i++ {
		elems = append(elems, mk(i, int(i)))
	}
	got := runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, func(a, b int) int { return a + b }, 0, windows(1, 3, 1, 3))
	})
	if want := []int{6, 9, 12}; !slices.Equal(values(got), want) {
		t.Fatalf("got %v, want %v", values(got), want)
	}
}

// Stop drains: all elements that entered the pipeline are aggregated, and the
// unbounded window generator ends after the last element.
func TestGracefulStop(t *testing.T) {
	var emitted atomic.Int64
	p := pipeline.New()
	src := p.AddSource("src", forever(&emitted))
	res := stage.AggregateInv(p, "agg", src, func(a, b int) int { return a + b }, func(a, b int) int { return a - b }, 0, windows(1, 5, 1, -1))
	got := collect(p, "sink", res)
	start(t, p)
	time.Sleep(30 * time.Millisecond)
	p.Stop()
	if err := wait(t, p); err != nil {
		t.Fatal(err)
	}
	n := emitted.Load()
	if n == 0 || int64(len(*got)) != n {
		t.Fatalf("got %d results for %d elements", len(*got), n)
	}
	for i, r := range *got { // window [l, l+4] over the timestamps 1..n
		l := int64(i + 1)
		if want := int(min(l+4, n) - l + 1); r.Value != want {
			t.Fatalf("result %d = %d, want %d", i, r.Value, want)
		}
	}
}

func TestShutdownTimeoutAborts(t *testing.T) {
	var emitted atomic.Int64
	p := pipeline.New()
	src := p.AddSource("src", forever(&emitted))
	res := stage.Aggregate(p, "agg", src, func(a, b int) int { return a + b }, 0, windows(1, 5, 1, -1))
	got := make(chan struct{}, 1)
	p.AddSink("stuck", res, func(ctx context.Context, _ stage.Result[tc, int]) error {
		select {
		case got <- struct{}{}:
		default:
		}
		<-ctx.Done()
		return ctx.Err()
	})
	start(t, p)
	<-got
	ctx, cancel := context.WithTimeout(context.Background(), 50*time.Millisecond)
	defer cancel()
	began := time.Now()
	if err := p.Shutdown(ctx); !errors.Is(err, context.DeadlineExceeded) {
		t.Fatalf("Shutdown = %v, want deadline exceeded", err)
	}
	if time.Since(began) > 2*time.Second {
		t.Fatal("Shutdown took too long")
	}
}

func TestPanicInOperator(t *testing.T) {
	var elems []el
	for i := uint64(1); i <= 50; i++ {
		elems = append(elems, mk(i, int(i)))
	}
	p := pipeline.New(pipeline.WithBufferSize(0))
	src := p.AddSource("src", source(elems))
	res := stage.Aggregate(p, "agg", src, func(a, b int) int {
		if b == 7 {
			panic("seven")
		}
		return a + b
	}, 0, windows(1, 5, 1, -1))
	collect(p, "sink", res)
	start(t, p)
	err := wait(t, p)
	var pe *pipeline.PanicError
	var se *pipeline.StageError
	if !errors.As(err, &pe) || !errors.As(err, &se) || se.Stage != "agg" {
		t.Fatalf("Wait = %v, want a PanicError of stage agg", err)
	}
}

// Stamp and a fold whose result type differs from the element type.
func TestStampAndFold(t *testing.T) {
	p := pipeline.New()
	words := p.AddSource("words", func(_ context.Context, emit func(string) error) error {
		for _, w := range []string{"a", "bb", "ccc", "dddd"} {
			if err := emit(w); err != nil {
				return err
			}
		}
		return nil
	})
	n := uint64(0)
	stamped := stage.Stamp(p, "stamp", words, func(w string) (tc, string) {
		n++
		return sliding.NewTimestampCounter(n), w
	})
	lengths := stage.AggregateFoldl(p, "len", stamped, func(r int, w string) int { return r + len(w) }, 0, windows(1, 2, 1, -1))
	got := collect(p, "sink", lengths)
	start(t, p)
	if err := wait(t, p); err != nil {
		t.Fatal(err)
	}
	var vs []int
	for _, r := range *got {
		vs = append(vs, r.Value)
	}
	if want := []int{3, 5, 7, 4}; !slices.Equal(vs, want) {
		t.Fatalf("got %v, want %v", vs, want)
	}
}

// ---- Watermarks, late elements, heartbeat ----

// A mark is an element with a negative data item; its timestamp is the
// watermark.
func isMark(v int) bool { return v < 0 }
func mark(ts uint64) el { return mk(ts, -1) }

// live is a running pipeline source -> stage -> results whose input the test
// feeds by hand.  The results arrive on a channel.
type live struct {
	t       *testing.T
	p       *pipeline.Pipeline
	feed    chan el
	results chan stage.Result[tc, int]
}

func newLive(t *testing.T, add func(*pipeline.Pipeline, pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]]) *live {
	p := pipeline.New(pipeline.WithBufferSize(0))
	l := &live{t: t, p: p, feed: make(chan el), results: make(chan stage.Result[tc, int], 100)}
	src := p.AddSource("src", func(ctx context.Context, emit func(el) error) error {
		for e := range l.feed {
			if err := emit(e); err != nil {
				return err
			}
		}
		return nil
	})
	p.AddSink("sink", add(p, src), func(_ context.Context, r stage.Result[tc, int]) error {
		l.results <- r
		return nil
	})
	return l
}

func (l *live) next() stage.Result[tc, int] {
	l.t.Helper()
	select {
	case r := <-l.results:
		return r
	case <-time.After(3 * time.Second):
		l.t.Fatal("no result")
		return stage.Result[tc, int]{}
	}
}

func (l *live) none() {
	l.t.Helper()
	select {
	case r := <-l.results:
		l.t.Fatalf("unexpected result %+v", r)
	case <-time.After(50 * time.Millisecond):
	}
}

func sum(a, b int) int { return a + b }

func TestMarksCompleteWindowsWhileInputIsOpen(t *testing.T) {
	l := newLive(t, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, sum, 0, windows(1, 5, 5, -1), stage.WithMarks(isMark))
	})
	start(t, l.p)
	l.feed <- mk(1, 10)
	l.feed <- mk(3, 20)
	l.none()            // [1,5] is not complete: an element at 5 or later could follow
	l.feed <- mark(5)   // nothing earlier than 5 follows, but 5 itself may: still open
	l.none()
	l.feed <- mark(6) // now [1,5] is complete
	if r := l.next(); r.Value != 30 || r.Window.Left != sliding.NewTimestampCounter(1) {
		t.Fatalf("got %+v", r)
	}
	l.feed <- mark(3) // outdated: ignored
	l.none()
	l.feed <- mk(5, 99) // late: 5 < 6, dropped by default
	l.feed <- mk(7, 1)
	l.feed <- mark(20) // completes [6,10] (7), [11,15] and [16,20]? [16,20] needs 21
	if r := l.next(); r.Value != 1 {
		t.Fatalf("got %+v", r)
	}
	if r := l.next(); r.Value != 0 {
		t.Fatalf("got %+v", r)
	}
	l.none() // [16,20] is not complete before a mark after 20
	close(l.feed)
	// The input ends: the window [16,20] begins no later than the progress 20.
	if r := l.next(); r.Window.Left != sliding.NewTimestampCounter(16) || r.Value != 0 {
		t.Fatalf("got %+v", r)
	}
	if err := wait(t, l.p); err != nil {
		t.Fatal(err)
	}
	l.none() // [21,25] lies beyond the progress and is dropped
}

func TestSkipEmpty(t *testing.T) {
	elems := []el{mk(1, 1), mk(2, 2), mk(9, 9), mk(10, 10)}
	got := runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, sum, 0, windows(1, 2, 2, -1), stage.WithSkipEmpty())
	})
	var vals []int
	for _, r := range got {
		vals = append(vals, r.Value)
	}
	// Windows: [1,2] = 3, [3,4] [5,6] [7,8] are empty, [9,10] = 19.
	if !slices.Equal(vals, []int{3, 19}) {
		t.Fatalf("got %v", vals)
	}
}

func TestLatePolicies(t *testing.T) {
	elems := []el{mk(1, 1), mk(5, 5), mk(3, 100), mk(6, 6)} // the element at 3 is late
	var seen []uint64
	hook := stage.WithOnLate(func(e el) { seen = append(seen, e.Timestamp.ToInt()) })
	run := func(opts ...stage.Option) []int {
		got := runStage(t, elems, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
			return stage.Aggregate(p, "agg", in, sum, 0, windows(1, 10, 10, -1), append(opts, hook)...)
		})
		var v []int
		for _, r := range got {
			v = append(v, r.Value)
		}
		return v
	}
	if v := run(); !slices.Equal(v, []int{12}) {
		t.Fatalf("drop: got %v", v)
	}
	if !slices.Equal(seen, []uint64{3}) {
		t.Fatalf("hook saw %v", seen)
	}
	if v := run(stage.WithLatePolicy(stage.LateLog)); !slices.Equal(v, []int{12}) {
		t.Fatalf("log: got %v", v)
	}
	if v := run(stage.WithLatePolicy(stage.LateIgnore)); !slices.Equal(v, []int{112}) {
		t.Fatalf("ignore: got %v", v)
	}

	p := pipeline.New(pipeline.WithBufferSize(0))
	src := p.AddSource("src", source(elems))
	collect(p, "sink", stage.Aggregate(p, "agg", src, sum, 0, windows(1, 10, 10, -1), stage.WithLatePolicy(stage.LateFail)))
	start(t, p)
	if err := wait(t, p); !errors.Is(err, stage.ErrLate) {
		t.Fatalf("fail: Wait = %v, want ErrLate", err)
	}
}

func TestPunctuation(t *testing.T) {
	// Every element completes the windows before its timestamp minus 2.
	l := newLive(t, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, sum, 0, windows(1, 3, 3, -1),
			stage.WithPunctuation(func(e el) (tc, bool) {
				ts := e.Timestamp.ToInt()
				return sliding.NewTimestampCounter(ts), ts > 2 // the element itself as a mark
			}))
	})
	start(t, l.p)
	l.feed <- mk(1, 1)
	l.feed <- mk(2, 2)
	l.none()
	l.feed <- mk(3, 3) // elements already complete [1,3] only when something after 3 arrives
	l.none()
	l.feed <- mk(4, 4) // an element after the window completes it
	if r := l.next(); r.Value != 6 {
		t.Fatalf("got %+v", r)
	}
	close(l.feed)
	if err := wait(t, l.p); err != nil {
		t.Fatal(err)
	}
}

func TestHeartbeatClosesWindowsWithoutInput(t *testing.T) {
	var clock atomic.Uint64
	l := newLive(t, func(p *pipeline.Pipeline, in pipeline.Stream[el]) pipeline.Stream[stage.Result[tc, int]] {
		return stage.Aggregate(p, "agg", in, sum, 0, windows(0, 10, 10, -1),
			stage.WithHeartbeat(5*time.Millisecond, func() tc { return sliding.NewTimestampCounter(clock.Load()) }))
	})
	start(t, l.p)
	l.feed <- mk(3, 7)
	l.none() // the clock is 0: the heartbeat's watermark does not complete [0,9]
	clock.Store(12)
	if r := l.next(); r.Value != 7 { // [0,9] is complete although no later element arrived
		t.Fatalf("got %+v", r)
	}
	l.none()
	clock.Store(35)
	if r := l.next(); r.Value != 0 || r.Window.Left != sliding.NewTimestampCounter(10) {
		t.Fatalf("got %+v", r)
	}
	close(l.feed)
	if err := wait(t, l.p); err != nil {
		t.Fatal(err)
	}
}

func TestOptionTypeMismatch(t *testing.T) {
	p := pipeline.New()
	src := p.AddSource("src", source(nil))
	collect(p, "sink", stage.Aggregate(p, "agg", src, sum, 0, windows(1, 2, 2, 3),
		stage.WithMarks(func(s string) bool { return s == "" }))) // the data type is int
	if err := p.Start(context.Background()); !errors.Is(err, pipeline.ErrOptionType) {
		t.Fatalf("Start = %v, want ErrOptionType", err)
	}
}

func TestHeartbeatInvalidInterval(t *testing.T) {
	p := pipeline.New()
	src := p.AddSource("src", source(nil))
	collect(p, "sink", stage.Aggregate(p, "agg", src, sum, 0, windows(1, 2, 2, 3),
		stage.WithHeartbeat(0, func() tc { return sliding.NewTimestampCounter(0) })))
	if err := p.Start(context.Background()); err == nil {
		t.Fatal("Start accepted a zero interval")
	}
}

// ---- Merge of marks, reordering by hand, aggregation ----

// reorder is a hand-written reordering stage: it holds elements back until a
// mark has passed them and then releases them in timestamp order.  It is what a
// pipeline designer writes with AddProcess after a merge.
func reorder(p *pipeline.Pipeline, name string, in pipeline.Stream[el]) pipeline.Stream[el] {
	return p.AddProcess(name, in, func(ctx context.Context, ch <-chan el, emit func(el) error) error {
		var buf []el
		release := func(w tc, all bool) error {
			slices.SortStableFunc(buf, func(a, b el) int { return sliding.Compare(a.Timestamp, b.Timestamp) })
			n := 0
			for n < len(buf) && (all || sliding.Compare(buf[n].Timestamp, w) < 0) {
				if err := emit(buf[n]); err != nil {
					return err
				}
				n++
			}
			buf = buf[n:]
			return nil
		}
		for e := range pipeline.Seq(ctx, ch) {
			if isMark(e.Data) {
				if err := release(e.Timestamp, false); err != nil {
					return err
				}
				if err := emit(e); err != nil {
					return err
				}
			} else {
				buf = append(buf, e)
			}
		}
		return release(tc{}, true)
	})
}

// A random ordered stream with a mark after every element.  The mark is the
// element's timestamp: nothing earlier follows.
func randomMarked(seed int64, n int) []el {
	r := rand.New(rand.NewSource(seed))
	var out []el
	ts := uint64(1)
	for i := 0; i < n; i++ {
		ts += uint64(r.Intn(3))
		out = append(out, mk(ts, 1+r.Intn(9)), mark(ts))
	}
	return out
}

func TestMergeMinReorderAggregate(t *testing.T) {
	for seed := int64(0); seed < 30; seed++ {
		a, b := randomMarked(seed*2, 40), randomMarked(seed*2+1, 25)

		// Reference: all elements sorted, aggregated directly.
		var all []el
		for _, e := range append(slices.Clone(a), b...) {
			if !isMark(e.Data) {
				all = append(all, e)
			}
		}
		slices.SortStableFunc(all, func(x, y el) int { return sliding.Compare(x.Timestamp, y.Timestamp) })
		maxTS := all[len(all)-1].Timestamp
		mkws := func() sliding.NextWindow[tc] { return windows(1, 4, 3, 200) }
		ws := mkws()
		wantRes := direct(all, func(in <-chan el, out chan<- int) { sliding.Aggregate(in, out, sum, 0, mkws()) })
		for i := 0; ; i++ {
			w, ok := ws()
			if !ok || maxTS.Before(w) {
				wantRes = wantRes[:i]
				break
			}
		}

		p := pipeline.New(pipeline.WithBufferSize(0))
		sa := p.AddSource("a", source(a))
		sb := p.AddSource("b", source(b))
		merged := stage.MergeMin(p, "merge", []pipeline.Stream[el]{sa, sb}, isMark, func(ts tc) int { return -1 })
		got := collect(p, "sink", stage.Aggregate(p, "agg", reorder(p, "reorder", merged), sum, 0, mkws(), stage.WithMarks(isMark)))
		start(t, p)
		if err := wait(t, p); err != nil {
			t.Fatal(err)
		}
		var vals []int
		for _, r := range *got {
			vals = append(vals, r.Value)
		}
		if !slices.Equal(vals, wantRes) {
			t.Fatalf("seed %d: got %v, want %v", seed, vals, wantRes)
		}
	}
}
