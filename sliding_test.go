package sliding_test

/*
import (
    "math/rand/v2"
    "slices"
    "testing"
    "github.com/flxch/sliding"
)


// General declarations (types and function) for the tests of the various
// sliding algorithms.


// A test case consists of the operator (possibly also the inverse operator),
// the stream of elements, the positions of the sliding window, and the expected
// aggregations for the windows.  Here, we fix for simplicity, the type of the
// elements to int.
type testcase struct {
    op       sliding.Op[int]
    inv      sliding.Op[int]
    elems    []int
    windows  []sliding.Window
    expected []int
}


// Functions for generating input for tests and benchmarks.

// n = stream length
// s = window size
// d = window shift
func fixedTestcase(op, inv sliding.Op[int], n, s, d int) testcase {
    tc := testcase{
        op:       op,
        inv:      inv,
        elems:    randomElems(n),
        windows:  fixedWindows(n, s, d),
    }
    tc.expected = aggregate(op, tc.elems, tc.windows)
    return tc
}

func fixedBenchmark(op, inv sliding.Op[int], n, s, d int) testcase {
    return testcase{
        op:       op,
        inv:      inv,
        elems:    randomElems(n),
        windows:  fixedWindows(n, s, d),
    }
}

// n = stream length
// m = number of windows
// t ~ window size
func randomTestcase(op, inv sliding.Op[int], n, m, t int) testcase {
    tc := testcase{
        op:       op,
        inv:      inv,
        elems:    randomElems(n),
        windows:  randomWindows(n, m, t),
    }
    tc.expected = aggregate(op, tc.elems, tc.windows)
    return tc
}

func randomBenchmark(op, inv sliding.Op[int], n, m, t int) testcase {
    return testcase{
        op:       op,
        inv:      inv,
        elems:    randomElems(n),
        windows:  randomWindows(n, m, t),
    }
}


func aggregate(op sliding.Op[int], elems []int, ws []sliding.Window) []int {
    aggregs := make([]int, len(ws))
    for i, w := range ws {
        aggregs[i] = elems[w.Left]
        for j := w.Left + 1; j <= w.Right; j++ {
            aggregs[i] = op(aggregs[i], elems[j])
        }
    }
    return aggregs
}

func randomElems(n int) []int {
    elems := make([]int, n)
    for i := 0; i < len(elems); i++ {
        elems[i] = int(rand.Int32())
    }
    return elems
}

func fixedWindows(n, s, d int) []sliding.Window {
    ws := []sliding.Window{}
    for i := 0; i < n - s; i += d {
        ws = append(ws, sliding.Window{Left: i, Right: min(n - 1, i + s)})
    }
    return ws
}

func randomWindows(n, m, t int) []sliding.Window {
    froms := make([]int, m + t)
    for i := 0; i < len(froms); i++ {
        froms[i] = rand.IntN(n)
    }
    slices.Sort(froms)

    ws := make([]sliding.Window, m + t)
    mr := froms[0] + rand.IntN(t)
    for i := 0; i < len(ws); i++ {
        //if i > 0 && froms[i] > ws[i-1].Right {
        //    // Big shift.
        //    ...
        //}
        if i > 0 {
            mr = max(froms[i] + rand.IntN(t), ws[i-1].Right)
        }
        ws[i] = sliding.Window{froms[i], min(n, mr)}
    }

    // Trim sliding window at the beginning and at the end.
    a := 0
    for a < len(ws) && ws[a].Left == 0 {
        a++
    }
    b := m - 1
    for b > 0 && ws[b].Right == n {
        b--
    }
    for len(ws[a:b+1]) < m {
        if a > 0 {
            a--
        }
        if b < m - 1 {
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
// a sliding window.
func TestRandomWindows(t *testing.T) {
    ws := randomWindows(1000, 500, 20)
    for i, w := range ws {
        t.Logf("%d: |[%d, %d]| = %d", i, w.Left, w.Right, w.Right - w.Left)
        if w.Left > w.Right {
            t.Errorf("empty window: %v", w)
        } else if i > 0 && w.Left < ws[i-1].Left {
            t.Errorf("left index moved backwards: %v -> %v", ws[i-1], w)
        } else if i > 0 && w.Right < ws[i-1].Right {
            t.Errorf("right index moved backwards: %v -> %v", ws[i-1], w)
        }
    }
}

*/
