package sliding

import (
	"slices"
	"testing"
)

func TestAggregateFoldl(t *testing.T) {
	elems := []Element[TimestampCounter, TimestampCounter, int]{
		NewElement(NewTimestampCounter(1), 1),
		NewElement(NewTimestampCounter(2), 2),
		NewElement(NewTimestampCounter(3), 3),
		NewElement(NewTimestampCounter(4), 4),
	}
	windows := []Window[TimestampCounter]{
		NewWindow(NewTimestampCounter(1), NewTimestampCounter(3)),
		NewWindow(NewTimestampCounter(2), NewTimestampCounter(4)),
	}
	expected := []int{16, 19}

	in := make(chan Element[TimestampCounter, TimestampCounter, int], len(elems))
	for _, e := range elems {
		in <- e
	}
	close(in)

	winIdx := 0
	ws := func() (Window[TimestampCounter], bool) {
		if winIdx >= len(windows) {
			return Window[TimestampCounter]{}, false
		}
		w := windows[winIdx]
		winIdx++
		return w, true
	}

	out := make(chan int, len(windows))
	go func() {
		AggregateFoldl(in, out, func(acc int, d int) int { return acc + d }, 10, ws)
		close(out)
	}()

	var res []int
	for s := range out {
		res = append(res, s)
	}

	if !slices.Equal(res, expected) {
		t.Errorf("AggregateFoldl expected %v, got %v", expected, res)
	}
}

func TestAggregateFoldr(t *testing.T) {
	elems := []Element[TimestampCounter, TimestampCounter, string]{
		NewElement(NewTimestampCounter(1), "a"),
		NewElement(NewTimestampCounter(2), "b"),
		NewElement(NewTimestampCounter(3), "c"),
		NewElement(NewTimestampCounter(4), "d"),
	}
	windows := []Window[TimestampCounter]{
		NewWindow(NewTimestampCounter(1), NewTimestampCounter(3)),
		NewWindow(NewTimestampCounter(2), NewTimestampCounter(4)),
	}
	expected := []string{"abc!", "bcd!"}

	in := make(chan Element[TimestampCounter, TimestampCounter, string], len(elems))
	for _, e := range elems {
		in <- e
	}
	close(in)

	winIdx := 0
	ws := func() (Window[TimestampCounter], bool) {
		if winIdx >= len(windows) {
			return Window[TimestampCounter]{}, false
		}
		w := windows[winIdx]
		winIdx++
		return w, true
	}

	out := make(chan string, len(windows))
	go func() {
		AggregateFoldr(in, out, func(d string, acc string) string { return d + acc }, "!", ws)
		close(out)
	}()

	var res []string
	for s := range out {
		res = append(res, s)
	}

	if !slices.Equal(res, expected) {
		t.Errorf("AggregateFoldr expected %v, got %v", expected, res)
	}
}
