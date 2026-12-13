package sliding

import (
    "fmt"
)


// For debugging, the foollowing functions might become handy.  There are of
// course no bugs!

func printWindow[T any](s string, win Window[T]) {
    fmt.Printf("%s: window=%v\n", s, win)
}

func printElem[TS Timestamp[T], T, D any](s string, elem Element[TS, T, D]) {
    fmt.Printf("%s: ts=%v, data=%v\n", s, elem.Timestamp, elem.Data)
}

func printLabel[T, D any](s string, lab label[T, D]) {
    fmt.Printf("%s: window=%v, data=%v\n", s, lab.window, lab.aggregation)
}


