package sliding


// Compare compares the timestamps a and b.  It returns a negative number if a
// is earlier than b, a positive number if a is later than b, and 0 if they are
// equal.  It uses only the Timestamp interface (a comparison of a with the
// window that consists of the single point b), so it works for all timestamp
// types.
func Compare[TS Timestamp[T], T any](a, b TS) int {
    w := Window[T]{Left: b.Value(), Right: b.Value()}
    switch {
    case a.Before(w):
        return -1
    case a.After(w):
        return 1
    }
    return 0
}
