package main

import (
	"bytes"
	"testing"
)

// Five distinct fragments suffice in any order. Duplicates, truncations,
// a sixth arrival and two concurrent losses must never produce a new image.
func TestRepair(t *testing.T) {
	payload := fixture(1234)[4:]
	var fragments [6][]byte
	fragments[5] = make([]byte, size)
	for j := 0; j < 5; j++ {
		fragments[j] = payload[j*size : (j+1)*size]
		xor(fragments[5], fragments[j])
	}
	for lost := range fragments {
		var a assembly
		count := 0
		for _, i := range []byte{5, 2, 1, 4, 0, 3} {
			if int(i) == lost {
				continue
			}
			if ok, _ := a.add(i, fragments[i][1:]); ok {
				t.Fatal("short fragment accepted")
			}
			count++
			ok, fixed := a.add(i, fragments[i])
			if ok != (count == 5) || fixed != (ok && lost != 5) {
				t.Fatalf("lost %d, received %d, complete=%v repaired=%v", lost, count, ok, fixed)
			}
			if ok, _ := a.add(i, fragments[i]); ok {
				t.Fatal("duplicate accepted")
			}
		}
		for j := 0; j < 5; j++ {
			if !bytes.Equal(fragments[j], a.data[j][:]) {
				t.Fatalf("lost %d, damaged fragment %d", lost, j)
			}
		}
		if ok, _ := a.add(byte(lost), fragments[lost]); ok {
			t.Fatal("late packet repeated the image")
		}
	}
}
