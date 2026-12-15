// Synthetic Live Frame transport trial. Only deterministic test bytes are
// exchanged. No ScreenCaptureKit, input API, credential or desktop access.
package main

import (
	"bytes"
	"context"
	"crypto/ed25519"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"encoding/base64"
	"encoding/binary"
	"fmt"
	"io"
	"math/big"
	"math/bits"
	rand2 "math/rand/v2"
	"net"
	"os"
	"sort"
	"sync"
	"sync/atomic"
	"time"

	"github.com/quic-go/quic-go"
)

func must(e error) {
	if e != nil {
		panic(e)
	}
}

// Drop selected outbound packets below QUIC. Report a successful send so
// the transport has to detect the loss through its usual acknowledgments.
type link struct {
	net.PacketConn
	peer         net.IP
	loss         atomic.Bool
	mu           sync.Mutex
	gen          *rand2.Rand
	count, drops atomic.Int64
}

func (p *link) ReadFrom(b []byte) (int, net.Addr, error) {
	for {
		n, a, e := p.PacketConn.ReadFrom(b)
		if e != nil || a.(*net.UDPAddr).IP.Equal(p.peer) {
			return n, a, e
		}
	}
}

func (p *link) WriteTo(b []byte, a net.Addr) (int, error) {
	if p.loss.Load() {
		p.mu.Lock()
		p.count.Add(1)
		drop := p.gen.Float64() < 0.05
		p.mu.Unlock()
		if drop {
			p.drops.Add(1)
			return len(b), nil
		}
	}
	return p.PacketConn.WriteTo(b, a)
}

const size = 960

func main() {
	ctx, cancel := context.WithTimeout(context.Background(), 125*time.Second)
	defer cancel()
	if !(len(os.Args) == 4 && os.Args[1] == "server" || len(os.Args) == 6 && os.Args[1] == "client") {
		fmt.Fprintln(os.Stderr, "usage: framewire server LOCAL PEER | framewire client LOCAL PEER PORT CERTIFICATE")
		os.Exit(2)
	}
	addr := net.ParseIP(os.Args[2])
	peer := net.ParseIP(os.Args[3])
	_, tail, _ := net.ParseCIDR("100.64.0.0/10")
	if !tail.Contains(addr) || !tail.Contains(peer) {
		panic("tailnet addresses required")
	}
	u, e := net.ListenUDP("udp4", &net.UDPAddr{IP: addr})
	must(e)
	defer u.Close()
	p := &link{PacketConn: u, peer: peer}
	cfg := &quic.Config{EnableDatagrams: true, MaxIdleTimeout: 5 * time.Second, DisablePathMTUDiscovery: true}
	t := &tls.Config{NextProtos: []string{"frame-probe-1"}, MinVersion: tls.VersionTLS13}
	if os.Args[1] == "server" {
		pub, key, e := ed25519.GenerateKey(rand.Reader)
		must(e)
		cert := &x509.Certificate{
			SerialNumber: big.NewInt(1),
			NotBefore:    time.Now().Add(-time.Minute),
			NotAfter:     time.Now().Add(time.Minute * 5),
			IPAddresses:  []net.IP{addr},
			KeyUsage:     x509.KeyUsageDigitalSignature,
		}
		der, e := x509.CreateCertificate(rand.Reader, cert, cert, pub, key)
		must(e)
		t.Certificates = []tls.Certificate{{Certificate: [][]byte{der}, PrivateKey: key}}
		l, e := quic.Listen(p, t, cfg)
		must(e)
		defer l.Close()
		fmt.Println(u.LocalAddr().(*net.UDPAddr).Port, base64.StdEncoding.EncodeToString(der))
		c, e := l.Accept(ctx)
		must(e)
		serve(ctx, c)
		return
	}
	der, e := base64.StdEncoding.DecodeString(os.Args[5])
	must(e)
	cert, e := x509.ParseCertificate(der)
	must(e)
	t.RootCAs = x509.NewCertPool()
	t.RootCAs.AddCert(cert)
	t.ServerName = peer.String()
	a, e := net.ResolveUDPAddr("udp4", net.JoinHostPort(peer.String(), os.Args[4]))
	must(e)
	c, e := quic.Dial(ctx, p, a, t, cfg)
	must(e)
	defer c.CloseWithError(0, "")
	trial(ctx, c, p)
}

func trial(ctx context.Context, c *quic.Conn, p *link) {
	s, e := c.OpenStreamSync(ctx)
	must(e)
	_, e = s.Write([]byte("!"))
	must(e)
	type ack struct {
		id    uint32
		at    time.Time
		fixed bool
	}
	replies := make(chan ack, 4096)
	go func() {
		var b [5]byte
		for {
			if _, e := io.ReadFull(s, b[:]); e != nil {
				return
			}
			replies <- ack{binary.BigEndian.Uint32(b[:]), time.Now(), b[4] == 1}
		}
	}()
	fmt.Println("run,mode,loss,sent,verified,stale,fixed,within16_7ms,within33_3ms,p50,p95,drops,eligible")
	for run := 0; run <= 32; run++ {
		group := (run - 1) / 4
		// Rotate first position across four blocks for each loss setting.
		mode := []string{"stream", "per-image", "datagram", "parity"}[(run+3+group/2)%4]
		if run == 0 {
			mode = "stream"
		}
		loss := group%2 == 1
		p.mu.Lock()
		p.gen = rand2.New(rand2.NewPCG(uint64(group+1), 99))
		p.count.Store(0)
		p.drops.Store(0)
		p.loss.Store(loss)
		p.mu.Unlock()
		n := 120
		if run == 0 {
			n = 24
		}
		sent := make([]time.Time, n)
		base := uint32(run * 1000)
		tick := time.NewTicker(time.Second / 60)
		for i := range sent {
			id := base + uint32(i)
			payload := fixture(id)
			<-tick.C
			sent[i] = time.Now()
			if mode == "per-image" {
				update, err := c.OpenUniStreamSync(ctx)
				must(err)
				_, err = update.Write(payload)
				must(err)
				must(update.Close())
			} else if mode == "stream" {
				_, e = s.Write(payload)
				must(e)
			} else {
				var parity [size]byte
				for j := 0; j < 5; j++ {
					part := payload[4+j*size : 4+(j+1)*size]
					xor(parity[:], part)
					must(c.SendDatagram(shard(id, byte(j), part)))
				}
				if mode == "parity" {
					must(c.SendDatagram(shard(id, 5, parity[:])))
				}
			}
		}
		tick.Stop()
		time.Sleep(350 * time.Millisecond)
		p.loss.Store(false)
		var samples []float64
		stale, fixed, verified, last := 0, 0, 0, -1
		for len(replies) > 0 {
			r := <-replies
			i := int(r.id) - int(base)
			if i < 0 || i >= n {
				continue
			}
			verified++
			if r.fixed {
				fixed++
			}
			// Never count an image already superseded by a newer one.
			if i <= last {
				stale++
				continue
			}
			last = i
			samples = append(samples, float64(r.at.Sub(sent[i]))/1e6)
		}
		sort.Float64s(samples)
		k := len(samples)
		if k == 0 {
			panic("no acknowledgments")
		}
		fmt.Printf("%d,%s,%t,%d,%d,%d,%d,%d,%d,%.1f,%.1f,%d,%d\n",
			run, mode, loss, n, verified, stale, fixed,
			sort.SearchFloat64s(samples, 1000.0/60), sort.SearchFloat64s(samples, 1000.0/30),
			samples[k/2], samples[(k*95-1)/100], p.drops.Load(), p.count.Load())
	}
}

// The payload is deterministic. The peer verifies the full image before
// sending a receipt, including when a parity fragment repairs a loss.
func fixture(id uint32) []byte {
	b := make([]byte, 4+5*size)
	binary.BigEndian.PutUint32(b, id)
	r := rand2.New(rand2.NewPCG(uint64(id), 31))
	for i := 4; i < len(b); i += 8 {
		binary.BigEndian.PutUint64(b[i:], r.Uint64())
	}
	return b
}

func xor(a, b []byte) {
	for i := range a {
		a[i] ^= b[i]
	}
}

func shard(id uint32, index byte, b []byte) []byte {
	p := make([]byte, size+5)
	binary.BigEndian.PutUint32(p, id)
	p[4] = index
	copy(p[5:], b)
	return p
}

type assembly struct {
	mask uint8
	data [6][size]byte
}

// The last fragment is the XOR of the first five. Any five suffice.
// Each id produces at most one receipt, even when the original arrives late.
func (a *assembly) add(i byte, part []byte) (bool, bool) {
	if i > 5 || len(part) != size || a.mask&(1<<i) != 0 || bits.OnesCount8(a.mask) >= 5 {
		return false, false
	}
	copy(a.data[i][:], part)
	a.mask |= 1 << i
	if bits.OnesCount8(a.mask) != 5 {
		return false, false
	}
	if a.mask == 31 {
		return true, false
	}
	j := bits.TrailingZeros8(^a.mask)
	for k := 0; k < 6; k++ {
		if k != j {
			xor(a.data[j][:], a.data[k][:])
		}
	}
	return true, true
}

func serve(ctx context.Context, c *quic.Conn) {
	s, e := c.AcceptStream(ctx)
	must(e)
	var ready [1]byte
	_, e = io.ReadFull(s, ready[:])
	must(e)
	var write sync.Mutex
	ack := func(id uint32, fixed bool) {
		write.Lock()
		defer write.Unlock()
		var b [5]byte
		binary.BigEndian.PutUint32(b[:], id)
		if fixed {
			b[4] = 1
		}
		s.Write(b[:])
	}
	go func() {
		var records [64]struct {
			id uint32
			a  assembly
		}
		for {
			p, e := c.ReceiveDatagram(ctx)
			if e != nil {
				return
			}
			if len(p) != 5+size {
				continue
			}
			id := binary.BigEndian.Uint32(p)
			rec := &records[id%64]
			if rec.id > id {
				continue
			}
			if rec.id != id {
				rec.id = id
				rec.a = assembly{}
			}
			ok, fixed := rec.a.add(p[4], p[5:])
			if !ok {
				continue
			}
			data := fixture(id)
			for j := 0; j < 5; j++ {
				if !bytes.Equal(rec.a.data[j][:], data[4+j*size:4+(j+1)*size]) {
					panic("damaged datagram")
				}
			}
			ack(id, fixed)
		}
	}()

	verify := func(r io.Reader) bool {
		buf := make([]byte, 4+5*size)
		if _, e := io.ReadFull(r, buf); e != nil {
			return false
		}
		id := binary.BigEndian.Uint32(buf)
		if !bytes.Equal(buf, fixture(id)) {
			panic("damaged stream")
		}
		ack(id, false)
		return true
	}
	go func() {
		for {
			update, e := c.AcceptUniStream(ctx)
			if e != nil {
				return
			}
			go func() {
				defer update.CancelRead(0)
				verify(update)
			}()
		}
	}()
	for verify(s) {
	}
}
