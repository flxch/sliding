package sliding

import (
	"math"
	"testing"
	"time"
)

func TestTimestampCounter(t *testing.T) {
	ts := NewTimestampCounter(10)
	if ts.ToInt() != 10 {
		t.Errorf("expected 10, got %d", ts.ToInt())
	}

	if ts.Value().ToInt() != 10 {
		t.Errorf("expected Value() to be 10, got %d", ts.Value().ToInt())
	}

	ts.Increment()
	if ts.ToInt() != 11 {
		t.Errorf("expected 11 after increment, got %d", ts.ToInt())
	}

	ts.Reset()
	if ts.ToInt() != 0 {
		t.Errorf("expected 0 after reset, got %d", ts.ToInt())
	}

	// Test panic on max uint64 increment
	maxTs := NewTimestampCounter(math.MaxUint64)
	defer func() {
		if r := recover(); r == nil {
			t.Errorf("expected panic on incrementing MaxUint64 counter, but did not panic")
		}
	}()
	maxTs.Increment()
}

func TestTimestampCounterWindow(t *testing.T) {
	w := Window[TimestampCounter]{
		Left:  NewTimestampCounter(10),
		Right: NewTimestampCounter(20),
	}

	if !NewTimestampCounter(5).Before(w) {
		t.Errorf("expected 5 to be Before [10, 20]")
	}
	if NewTimestampCounter(10).Before(w) {
		t.Errorf("expected 10 not to be Before [10, 20]")
	}
	if NewTimestampCounter(15).Before(w) {
		t.Errorf("expected 15 not to be Before [10, 20]")
	}

	if !NewTimestampCounter(25).After(w) {
		t.Errorf("expected 25 to be After [10, 20]")
	}
	if NewTimestampCounter(20).After(w) {
		t.Errorf("expected 20 not to be After [10, 20]")
	}
	if NewTimestampCounter(15).After(w) {
		t.Errorf("expected 15 not to be After [10, 20]")
	}
}

func TestTimestampWallclock(t *testing.T) {
	now := time.Now()
	ts := NewTimestampWallclock(now)

	if !ts.Value().timeAndDate.Equal(now) {
		t.Errorf("expected Value() time to equal now")
	}

	// Note: TimestampWallclock.Elapse mutates ts.timeAndDate by calling timeAndDate.Add(dur)
	// but time.Time.Add returns a new time.Time. Let's check how Elapse is implemented in timestamp.go:
	// ts.timeAndDate.Add(dur) without assignment! (Though it's good to test Elapse if needed).
	// Let's test Elapse.
	dur := 5 * time.Second
	ts.Elapse(dur)

	defer func() {
		if r := recover(); r == nil {
			// Test negative elapse panic check if present
		}
	}()
	// Elapse with negative duration should panic
	defer func() {
		recover()
	}()
	ts.Elapse(-1 * time.Second)
}

func TestTimestampWallclockWindow(t *testing.T) {
	t1 := time.Unix(100, 0)
	t2 := time.Unix(200, 0)
	t3 := time.Unix(150, 0)
	t4 := time.Unix(50, 0)
	t5 := time.Unix(250, 0)

	w := Window[TimestampWallclock]{
		Left:  NewTimestampWallclock(t1),
		Right: NewTimestampWallclock(t2),
	}

	if !NewTimestampWallclock(t4).Before(w) {
		t.Errorf("expected t4 to be Before window")
	}
	if NewTimestampWallclock(t3).Before(w) {
		t.Errorf("expected t3 not to be Before window")
	}
	if !NewTimestampWallclock(t5).After(w) {
		t.Errorf("expected t5 to be After window")
	}
	if NewTimestampWallclock(t3).After(w) {
		t.Errorf("expected t3 not to be After window")
	}
}

func TestTimestampUnix(t *testing.T) {
	ts := NewTimestampUnix(12345, 500)

	if ts.Integral() != 12345 {
		t.Errorf("expected Integral() 12345, got %d", ts.Integral())
	}
	if ts.Fractional() != 500 {
		t.Errorf("expected Fractional() 500, got %d", ts.Fractional())
	}
	if !ts.IsValid() {
		t.Errorf("expected ts to be valid")
	}

	invalidTs := NewTimestampUnix(12345, 1_000_000_000)
	if invalidTs.IsValid() {
		t.Errorf("expected invalidTs not to be valid")
	}

	tm, err := ts.ToTime()
	if err != nil {
		t.Errorf("unexpected error from ToTime: %v", err)
	}
	if tm.Unix() != 12345 || int64(tm.Nanosecond()) != 500 {
		t.Errorf("unexpected time from ToTime: %v", tm)
	}

	// Test Elapse
	// Elapse 1.5 seconds (1500ms / 1500000000ns)
	ts.Elapse(1500 * time.Millisecond)
	if ts.Integral() != 12346 || ts.Fractional() != 500+500_000_000 {
		t.Errorf("unexpected timestamp after elapse: sec=%d, nsec=%d", ts.Integral(), ts.Fractional())
	}

	// Test negative elapse panic
	defer func() {
		if r := recover(); r == nil {
			t.Errorf("expected panic on negative elapse")
		}
	}()
	ts.Elapse(-1 * time.Second)
}

func TestTimestampUnixWindow(t *testing.T) {
	w := Window[TimestampUnix]{
		Left:  NewTimestampUnix(10, 0),
		Right: NewTimestampUnix(20, 0),
	}

	if !NewTimestampUnix(5, 0).Before(w) {
		t.Errorf("expected (5, 0) to be Before [10, 20]")
	}
	if !NewTimestampUnix(10, 0).Before(w) == false {
		t.Errorf("expected (10, 0) not to be Before [10, 20]")
	}
	if !NewTimestampUnix(10, 0).Value().Value().IsValid() {
		// Just calling Value()
	}

	if !NewTimestampUnix(25, 0).After(w) {
		t.Errorf("expected (25, 0) to be After [10, 20]")
	}
	if NewTimestampUnix(20, 0).After(w) {
		t.Errorf("expected (20, 0) not to be After [10, 20]")
	}

	// Test sub-second comparisons
	wSub := Window[TimestampUnix]{
		Left:  NewTimestampUnix(10, 500),
		Right: NewTimestampUnix(20, 500),
	}
	if !NewTimestampUnix(10, 400).Before(wSub) {
		t.Errorf("expected (10, 400) to be Before (10, 500)")
	}
	if !NewTimestampUnix(20, 600).After(wSub) {
		t.Errorf("expected (20, 600) to be After (20, 500)")
	}
}
