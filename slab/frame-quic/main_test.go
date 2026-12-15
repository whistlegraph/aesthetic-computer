package main

import (
	"bytes"
	"encoding/binary"
	"encoding/json"
	"io"
	"net"
	"testing"
	"time"
)

func TestRequireDistinctTailnetAddresses(t *testing.T) {
	for _, tc := range []struct {
		host, peer string
		ok         bool
	}{
		{"100.64.0.1", "100.127.255.254", true},
		{"100.63.0.1", "100.127.255.254", false},
		{"100.64.0.1", "100.128.0.1", false},
		{"100.64.0.1", "100.64.0.1", false},
		{"127.0.0.1", "100.64.0.1", false},
		{"100.64.0.1", "", false},
	} {
		if endpoints(net.ParseIP(tc.host), net.ParseIP(tc.peer)) != tc.ok {
			t.Errorf("unexpected address decision for %v", tc)
		}
	}
}

func image(n int) []byte {
	b := bytes.Repeat([]byte{91}, 12+n)
	copy(b[:4], "ACF2")
	binary.BigEndian.PutUint32(b[4:], uint32(n))
	binary.BigEndian.PutUint32(b[8:], 0)
	return b
}
func TestRejectDamagedFrames(t *testing.T) {
	huge := image(1)
	binary.BigEndian.PutUint32(huge[8:], 0xffffffff)
	for _, b := range [][]byte{[]byte("bad"), bytes.Repeat([]byte("M"), 12), huge, image(0), image(120)[:95]} {
		if frame(io.Discard, bytes.NewReader(b)) == nil {
			t.Fatal("invalid frame accepted")
		}
	}
}

// Exercise the real QUIC connection with loopback sockets passed directly
// to the protocol implementation. Production binding still requires a tailnet.
func TestRelay(t *testing.T) {
	for _, scenario := range []string{"images", "bad token", "wrong certificate"} {
		t.Run(scenario, func(t *testing.T) {
			host := net.IPv4(127, 0, 0, 1)
			socket := func() *net.UDPConn {
				u, err := net.ListenUDP("udp4", &net.UDPAddr{IP: host})
				if err != nil {
					t.Fatal(err)
				}
				t.Cleanup(func() { u.Close() })
				return u
			}
			tx, rx := socket(), socket()
			offers, announce := io.Pipe()
			images, source := io.Pipe()
			results, output := io.Pipe()
			defer source.Close()
			defer offers.Close()
			defer results.Close()
			go func() { announce.CloseWithError(serve(tx, images, announce, host, host)) }()
			var o offer
			if err := json.NewDecoder(offers).Decode(&o); err != nil {
				t.Fatal(err)
			}
			if scenario == "bad token" {
				o.Token[0] ^= 1
			}
			if scenario == "wrong certificate" {
				o.Certificate = nil
			}
			done := make(chan error, 1)
			go func() {
				if scenario != "images" {
					err := connect(rx, o, output)
					output.CloseWithError(err)
					return
				}
				go func() { output.CloseWithError(connect(rx, o, output)) }()
				for _, n := range []int{17, 131072, 600} {
					if _, err := source.Write(image(n)); err != nil {
						done <- err
						return
					}
				}
			}()
			go func() {
				var ready [1]byte
				_, err := io.ReadFull(results, ready[:])
				if scenario != "images" {
					if err == nil {
						done <- invalid
					} else {
						done <- nil
					}
					return
				}
				if err != nil || ready[0] != 'Q' {
					done <- invalid
					return
				}
				for _, n := range []int{17, 131072, 600} {
					b := make([]byte, n+12)
					if _, err := io.ReadFull(results, b); err != nil {
						done <- err
						return
					}
					if !bytes.Equal(b, image(n)) {
						done <- invalid
						return
					}
				}
				done <- nil
			}()
			select {
			case err := <-done:
				if err != nil {
					t.Fatal(err)
				}
			case <-time.After(5 * time.Second):
				t.Fatal("relay timed out")
			}
		})
	}
}
