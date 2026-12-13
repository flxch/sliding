package sliding_test

import (
    "math/rand/v2"
    "slices"
    "testing"
    "github.com/flxch/sliding"
)


// General declarations (types and function) for the tests of the various
// sliding algorithms using the new generic API.


// A test case consists of the operator (possibly also the inverse operator),
// the stream of elements, the positions of the sliding window, and the expected
// aggregations for the windows. Here, we fix for simplicity, the type of the
// elements to int and use TimestampCounter for timestamps.
type testcase struct {
    op       sliding.Op[int]
    inv      sliding.Op[int]
    elems    []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int]
    windows  []sliding.Window[sliding.TimestampCounter]
    expected []int
}


// Functions for generating input for tests and benchmarks.

// n = stream length
// s = window size
// d = window shift
func fixedTestcase(op, inv sliding.Op[int], n, s, d int) testcase {
    tc := testcase{
        op:      op,
        inv:     inv,
        elems:   randomElements(n),
        windows: fixedWindows(n, s, d),
    }
    tc.expected = aggregateElements(op, tc.elems, tc.windows)
    return tc
}

func fixedBenchmark(op, inv sliding.Op[int], n, s, d int) testcase {
    return testcase{
        op:      op,
        inv:     inv,
        elems:   randomElements(n),
        windows: fixedWindows(n, s, d),
    }
}

// n = stream length
// m = number of windows
// t ~ window size
func randomTestcase(op, inv sliding.Op[int], n, m, t int) testcase {
    tc := testcase{
        op:      op,
        inv:     inv,
        elems:   randomElements(n),
        windows: randomWindows(n, m, t),
    }
    tc.expected = aggregateElements(op, tc.elems, tc.windows)
    return tc
}

func randomBenchmark(op, inv sliding.Op[int], n, m, t int) testcase {
    return testcase{
        op:      op,
        inv:     inv,
        elems:   randomElements(n),
        windows: randomWindows(n, m, t),
    }
}

// Aggregate the expected results for the test case using the new element/window
// types.
func aggregateElements(op sliding.Op[int], elems []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], ws []sliding.Window[sliding.TimestampCounter]) []int {
    aggregs := make([]int, len(ws))
    for i, w := range ws {
        // Find all elements within the window.
        var values []int
        for _, e := range elems {
            if !e.Timestamp.Before(w) && !e.Timestamp.After(w) {
                values = append(values, e.Data)
            }
        }
        if len(values) == 0 {
            aggregs[i] = 0 // or another neutral element if needed
        } else {
            agg := values[0]
            for _, v := range values[1:] {
                agg = op(agg, v)
            }
            aggregs[i] = agg
        }
    }
    return aggregs
}

// Generate random elements with TimestampCounter timestamps.
func randomElements(n int) []sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int] {
    elems := make([]sliding.Element[sliding.TimestampCounter, sliding.TimestampCounter, int], n)
    for i := 0; i < n; i++ {
        elems[i] = sliding.NewElement(sliding.NewTimestampCounter(uint64(i)), int(rand.Int32()))
    }
    return elems
}

// Generate fixed windows using TimestampCounter.
func fixedWindows(n, s, d int) []sliding.Window[sliding.TimestampCounter] {
    ws := []sliding.Window[sliding.TimestampCounter]{}
    for i := 0; i < n-s; i += d {
        left := sliding.NewTimestampCounter(uint64(i))
        right := sliding.NewTimestampCounter(uint64(min(n-1, i+s)))
        ws = append(ws, sliding.NewWindow(left, right))
    }
    return ws
}

// Generate random windows using TimestampCounter.
func randomWindows(n, m, t int) []sliding.Window[sliding.TimestampCounter] {
    froms := make([]int, m+t)
    for i := 0; i < len(froms); i++ {
        froms[i] = rand.IntN(n)
    }
    slices.Sort(froms)

    ws := make([]sliding.Window[sliding.TimestampCounter], m+t)
    mr := froms[0] + rand.IntN(t)
    for i := 0; i < len(ws); i++ {
        if i > 0 {
            mr = max(froms[i]+rand.IntN(t), int(ws[i-1].Right.ToInt()))
        }
        left := sliding.NewTimestampCounter(uint64(froms[i]))
        right := sliding.NewTimestampCounter(uint64(min(n, mr)))
        ws[i] = sliding.NewWindow(left, right)
    }

    // Trim sliding window at the beginning and at the end.
    a := 0
    for a < len(ws) && ws[a].Left.ToInt() == 0 {
        a++
    }
    b := m - 1
    for b > 0 && ws[b].Right.ToInt() == uint64(n) {
        b--
    }
    for len(ws[a:b+1]) < m {
        if a > 0 {
            a--
        }
        if b < m-1 {
            b++
        }
    }
    if len(ws[a:b+1]) != m {
        // Not enough windows.
        if a > 0 {
            a--
        } else {
            b++
        }
    }

    return ws[a:b+1]
}


// Test that the randomly generated window sequence satisfies the conditions of
// a sliding window (updated for TimestampCounter).
func TestRandomWindows(t *testing.T) {
    ws := randomWindows(1000, 500, 20)
    for i, w := range ws {
        l, r := w.Left.ToInt(), w.Right.ToInt()
        t.Logf("%d: |[%d, %d]| = %d", i, l, r, r - l)
        if l > r {
            t.Errorf("empty window: %v", w)
        } else if i > 0 && l < ws[i - 1].Left.ToInt() {
            t.Errorf("left index moved backwards: %v -> %v", ws[i - 1], w)
        } else if i > 0 && r < ws[i - 1].Right.ToInt() {
            t.Errorf("right index moved backwards: %v -> %v", ws[i - 1], w)
        }
    }
}

