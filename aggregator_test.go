package sliding_test

import (
    "math/rand"
    "testing"

    "github.com/flxch/sliding"
)

type tsC = sliding.TimestampCounter

func ts(n uint64) tsC { return sliding.NewTimestampCounter(n) }

// A scenario is a random ordered stream and a finite sequence of windows that
// move to the right.
type scenario struct {
    elems []sliding.Element[tsC, tsC, string]
    wins  []sliding.Window[tsC]
}

func randomScenario(r *rand.Rand) scenario {
    var sc scenario
    n := r.Intn(40)
    t := uint64(r.Intn(5))
    for i := 0; i < n; i++ {
        t += uint64(r.Intn(4)) // 0: equal timestamps
        sc.elems = append(sc.elems, sliding.NewElement(ts(t), string(rune('a'+i%26))))
    }
    size := uint64(1 + r.Intn(8))
    step := uint64(1 + r.Intn(8))
    left := uint64(r.Intn(5))
    for i, nw := 0, r.Intn(30); i < nw; i++ {
        sc.wins = append(sc.wins, sliding.NewWindow(ts(left), ts(left+size-1)))
        left += step
    }
    return sc
}

func (sc scenario) ws() sliding.NextWindow[tsC] {
    i := 0
    return func() (sliding.Window[tsC], bool) {
        if i >= len(sc.wins) {
            return sliding.Window[tsC]{}, false
        }
        i++
        return sc.wins[i-1], true
    }
}

func (sc scenario) channel() <-chan sliding.Element[tsC, tsC, string] {
    in := make(chan sliding.Element[tsC, tsC, string], len(sc.elems))
    for _, e := range sc.elems {
        in <- e
    }
    close(in)
    return in
}

// expectedCount returns how many windows an Aggregator emits for sc: those that
// begin no later than the last element.
func (sc scenario) expectedCount() int {
    if len(sc.elems) == 0 {
        return 0
    }
    last := sc.elems[len(sc.elems)-1].Timestamp
    n := 0
    for _, w := range sc.wins {
        if last.Before(w) {
            break
        }
        n++
    }
    return n
}

func concat(a, b string) string { return a + b }

// oracle runs a channel function on sc and returns its outputs.
func oracle[R any](sc scenario, run func(in <-chan sliding.Element[tsC, tsC, string], out chan<- R, ws sliding.NextWindow[tsC])) []R {
    out := make(chan R, len(sc.wins)+1)
    run(sc.channel(), out, sc.ws())
    close(out)
    var rs []R
    for r := range out {
        rs = append(rs, r)
    }
    return rs
}

// pushed runs an Aggregator on sc, with a watermark between the elements if
// marks is set.  It returns the emitted windows and values.
func pushed[R any](sc scenario, a *sliding.Aggregator[tsC, tsC, string, R], marks bool) ([]sliding.Window[tsC], []R) {
    var ws []sliding.Window[tsC]
    var rs []R
    emit := func(w sliding.Window[tsC], r R) {
        ws = append(ws, w)
        rs = append(rs, r)
    }
    for i, e := range sc.elems {
        if marks && i > 0 {
            // The watermark is the timestamp of the next element: nothing
            // earlier follows.
            a.Advance(e.Timestamp, emit)
        }
        a.Push(e, emit)
    }
    a.Close(emit)
    return ws, rs
}

func checkEqual[R comparable](t *testing.T, name string, seed int64, sc scenario, got []R, gotW []sliding.Window[tsC], want []R) {
    t.Helper()
    n := sc.expectedCount()
    if len(got) != n || len(gotW) != n {
        t.Fatalf("%s seed %d: %d results, want %d (elems %v wins %v)", name, seed, len(got), n, sc.elems, sc.wins)
    }
    for i := range got {
        if gotW[i] != sc.wins[i] {
            t.Fatalf("%s seed %d window %d: got %v, want %v", name, seed, i, gotW[i], sc.wins[i])
        }
        if got[i] != want[i] {
            t.Fatalf("%s seed %d window %d %v: got %v, want %v (elems %v)", name, seed, i, sc.wins[i], got[i], want[i], sc.elems)
        }
    }
}

// The push aggregators compute the same values as the channel functions, with
// and without watermarks between the elements.
func TestAggregatorMatchesChannelFunctions(t *testing.T) {
    for seed := int64(0); seed < 600; seed++ {
        r := rand.New(rand.NewSource(seed))
        sc := randomScenario(r)
        for _, marks := range []bool{false, true} {
            // Aggregate, associative concatenation.
            want := oracle(sc, func(in <-chan sliding.Element[tsC, tsC, string], out chan<- string, ws sliding.NextWindow[tsC]) {
                sliding.Aggregate(in, out, concat, "", ws)
            })
            w, got := pushed(sc, sliding.NewAggregator[tsC, tsC](concat, "", sc.ws()), marks)
            checkEqual(t, "Aggregate", seed, sc, got, w, want)

            want = oracle(sc, func(in <-chan sliding.Element[tsC, tsC, string], out chan<- string, ws sliding.NextWindow[tsC]) {
                sliding.AggregateAssoc(in, out, concat, "", ws)
            })
            w, got = pushed(sc, sliding.NewAggregatorAssoc[tsC, tsC](concat, "", sc.ws()), marks)
            checkEqual(t, "Assoc", seed, sc, got, w, want)

            // Fold: R differs from D (count and concatenation as a pair string).
            foldl := func(acc string, d string) string { return acc + d }
            want = oracle(sc, func(in <-chan sliding.Element[tsC, tsC, string], out chan<- string, ws sliding.NextWindow[tsC]) {
                sliding.AggregateFoldl(in, out, foldl, "<", ws)
            })
            w, got = pushed(sc, sliding.NewAggregatorFoldl[tsC, tsC](foldl, "<", sc.ws()), marks)
            checkEqual(t, "Foldl", seed, sc, got, w, want)

            foldr := func(d string, acc string) string { return acc + d }
            want = oracle(sc, func(in <-chan sliding.Element[tsC, tsC, string], out chan<- string, ws sliding.NextWindow[tsC]) {
                sliding.AggregateFoldr(in, out, foldr, ">", ws)
            })
            w, got = pushed(sc, sliding.NewAggregatorFoldr[tsC, tsC](foldr, ">", sc.ws()), marks)
            checkEqual(t, "Foldr", seed, sc, got, w, want)
        }
    }
}

// AggregateInv works on numbers: the operator is the sum and the inverse the
// difference.
func TestAggregatorInvMatchesChannelFunction(t *testing.T) {
    add := func(a, b int) int { return a + b }
    sub := func(a, b int) int { return a - b }
    for seed := int64(0); seed < 600; seed++ {
        r := rand.New(rand.NewSource(seed))
        sc := randomScenario(r)
        in := make(chan sliding.Element[tsC, tsC, int], len(sc.elems))
        var elems []sliding.Element[tsC, tsC, int]
        for i, e := range sc.elems {
            ne := sliding.NewElement(e.Timestamp, 1+i*7%13)
            elems = append(elems, ne)
            in <- ne
        }
        close(in)
        out := make(chan int, len(sc.wins)+1)
        sliding.AggregateInv(in, out, add, sub, 0, sc.ws())
        close(out)
        var want []int
        for v := range out {
            want = append(want, v)
        }

        a := sliding.NewAggregatorInv[tsC, tsC](add, sub, 0, sc.ws())
        var got []int
        var gotW []sliding.Window[tsC]
        emit := func(w sliding.Window[tsC], v int) {
            gotW = append(gotW, w)
            got = append(got, v)
        }
        for _, e := range elems {
            a.Push(e, emit)
        }
        a.Close(emit)
        checkEqual(t, "Inv", seed, sc, got, gotW, want)
    }
}

func TestAggregatorWatermarks(t *testing.T) {
    var gotW []sliding.Window[tsC]
    var got []int
    emit := func(w sliding.Window[tsC], v int) { gotW, got = append(gotW, w), append(got, v) }
    i := uint64(0)
    ws := func() (sliding.Window[tsC], bool) { // [0,9], [10,19], ...
        w := sliding.NewWindow(ts(i*10), ts(i*10+9))
        i++
        return w, true
    }
    a := sliding.NewAggregator[tsC, tsC](func(a, b int) int { return a + b }, 0, ws)

    a.Push(sliding.NewElement(ts(3), 1), emit)
    a.Push(sliding.NewElement(ts(5), 2), emit)
    if len(got) != 0 {
        t.Fatalf("window complete too early: %v", got)
    }
    a.Advance(ts(9), emit) // nothing earlier than 9 follows: [0,9] is not yet complete
    if len(got) != 0 {
        t.Fatalf("watermark 9 completed [0,9]: %v", got)
    }
    a.Advance(ts(10), emit) // nothing earlier than 10 follows: [0,9] is complete
    if len(got) != 1 || got[0] != 3 {
        t.Fatalf("got %v, want [3]", got)
    }
    a.Advance(ts(4), emit) // backwards: ignored
    a.Advance(ts(35), emit) // completes [10,19] (empty) and [20,29] (empty)
    if want := []int{3, 0, 0}; len(got) != 3 || got[1] != want[1] || got[2] != want[2] {
        t.Fatalf("got %v, want %v", got, want)
    }
    // The window [30,39] is only partly covered by the progress 35.
    a.Close(emit)
    if len(got) != 4 || got[3] != 0 || gotW[3].Left != ts(30) {
        t.Fatalf("after Close: got %v %v", got, gotW)
    }
    a.Push(sliding.NewElement(ts(99), 1), emit) // ignored after Close
    if len(got) != 4 {
        t.Fatalf("Push after Close emitted")
    }
}

func TestAggregatorEmptyAndFinite(t *testing.T) {
    emit := func(w sliding.Window[tsC], v int) { t.Fatalf("unexpected result %v", v) }
    i := 0
    ws := func() (sliding.Window[tsC], bool) { i++; return sliding.NewWindow(ts(0), ts(5)), i == 1 }
    a := sliding.NewAggregator[tsC, tsC](func(a, b int) int { return a + b }, 0, ws)
    a.Close(emit) // no element and no watermark: nothing is emitted
    if _, ok := a.Progress(); ok {
        t.Fatal("progress without input")
    }
}

func TestCompare(t *testing.T) {
    if sliding.Compare(ts(1), ts(2)) >= 0 || sliding.Compare(ts(2), ts(1)) <= 0 || sliding.Compare(ts(3), ts(3)) != 0 {
        t.Fatal("Compare(TimestampCounter)")
    }
    u := sliding.NewTimestampUnix
    if sliding.Compare(u(1, 5), u(1, 6)) >= 0 || sliding.Compare(u(2, 0), u(1, 999)) <= 0 || sliding.Compare(u(1, 5), u(1, 5)) != 0 {
        t.Fatal("Compare(TimestampUnix)")
    }
}
