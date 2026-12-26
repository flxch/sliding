package sliding

import (
    "fmt"
)


// For debugging, the foollowing functions might become handy.  There are of
// course no bugs!

func printWindow[T any](s string, win Window[T]) {
    fmt.Printf("%s: window=%v\n", s, win)
}

// printElem prints an element with a prefix, for debugging.
func printElem[TS Timestamp[T], T, D any](s string, elem Element[TS, T, D]) {
    fmt.Printf("%s: ts=%v, data=%v\n", s, elem.Timestamp, elem.Data)
}

// printLabel prints the label of a tree node with a prefix, for debugging.
func printLabel[T, D any](s string, lab label[T, D]) {
    fmt.Printf("%s: window=%v, data=%v\n", s, lab.window, lab.aggregation)
}


