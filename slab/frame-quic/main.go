// frame-quic transports only the output of an authenticated SSH live relay.
// One short-lived connection, one reliable unidirectional stream per image.
// No native socket, command parser, capture permission or persistent keys.
package main

import (
	"context"
	"crypto/ed25519"
	"crypto/rand"
	"crypto/subtle"
	"crypto/tls"
	"crypto/x509"
	"encoding/binary"
	"encoding/json"
	"errors"
	"io"
	"math/big"
	"net"
	"os"
	"strings"
	"time"

	"github.com/quic-go/quic-go"
)

const (
	setup    = 2500 * time.Millisecond
	maxFrame = 16 << 20
	protocol = "slab-live-1"
)

var invalid = errors.New("invalid live connection")
var _, tail, _ = net.ParseCIDR("100.64.0.0/10")

// Sent once inside the authenticated SSH response, never on the command
// line or in the MCP response. The client pins this ephemeral certificate.
type offer struct {
	Host        net.IP
	Peer        net.IP
	Port        int
	Certificate []byte
	Token       []byte
}

func endpoints(host, peer net.IP) bool {
	return tail.Contains(host) && tail.Contains(peer) && !host.Equal(peer)
}

type filtered struct {
	net.PacketConn
	peer net.IP
}

func (p filtered) ReadFrom(b []byte) (int, net.Addr, error) {
	for {
		n, addr, err := p.PacketConn.ReadFrom(b)
		if err != nil || addr.(*net.UDPAddr).IP.Equal(p.peer) {
			return n, addr, err
		}
	}
}

func packet(local, peer net.IP) (net.PacketConn, error) {
	if !endpoints(local, peer) {
		return nil, invalid
	}
	u, err := net.ListenUDP("udp4", &net.UDPAddr{IP: local})
	if err != nil {
		return nil, err
	}
	return filtered{u, peer}, nil
}

func config() *quic.Config {
	return &quic.Config{HandshakeIdleTimeout: setup, MaxIdleTimeout: 14 * time.Second, MaxIncomingStreams: 1, MaxIncomingUniStreams: 4}
}

func frame(dst io.Writer, src io.Reader) error {
	var h [12]byte
	if _, err := io.ReadFull(src, h[:]); err != nil {
		return err
	}
	n := int64(binary.BigEndian.Uint32(h[4:])) + int64(binary.BigEndian.Uint32(h[8:]))
	if string(h[:4]) != "ACF2" || n > maxFrame || n == 0 {
		return invalid
	}
	if _, err := dst.Write(h[:]); err != nil {
		return err
	}
	_, err := io.CopyN(dst, src, n)
	return err
}

func send(in io.Reader, out io.Writer, host, peer net.IP) error {
	sock, err := packet(host, peer)
	if err != nil {
		return err
	}
	defer sock.Close()
	return serve(sock, in, out, host, peer)
}

func serve(sock net.PacketConn, in io.Reader, out io.Writer, host, peer net.IP) error {
	pub, key, err := ed25519.GenerateKey(rand.Reader)
	if err != nil {
		return err
	}
	cert := &x509.Certificate{SerialNumber: big.NewInt(1), NotBefore: time.Now().Add(-time.Minute),
		NotAfter: time.Now().Add(2 * time.Minute), KeyUsage: x509.KeyUsageDigitalSignature, IPAddresses: []net.IP{host}}
	der, err := x509.CreateCertificate(rand.Reader, cert, cert, pub, key)
	if err != nil {
		return err
	}
	l, err := quic.Listen(sock, &tls.Config{MinVersion: tls.VersionTLS13, NextProtos: []string{protocol},
		Certificates: []tls.Certificate{{Certificate: [][]byte{der}, PrivateKey: key}}}, config())
	if err != nil {
		return err
	}
	defer l.Close()
	ctx, cancel := context.WithTimeout(context.Background(), setup)
	defer cancel()
	token := make([]byte, 32)
	if _, err = rand.Read(token); err != nil {
		return err
	}
	if err = json.NewEncoder(out).Encode(offer{host, peer, sock.LocalAddr().(*net.UDPAddr).Port, der, token}); err != nil {
		return err
	}
	c, err := l.Accept(ctx)
	if err != nil {
		return err
	}
	defer c.CloseWithError(0, "")
	auth, err := c.AcceptStream(ctx)
	if err != nil {
		return err
	}
	auth.SetDeadline(time.Now().Add(setup))
	got := make([]byte, 32)
	if _, err = io.ReadFull(auth, got); err != nil || subtle.ConstantTimeCompare(got, token) != 1 {
		return invalid
	}
	if _, err = auth.Write([]byte{'Q'}); err != nil {
		return err
	}
	if err = auth.Close(); err != nil {
		return err
	}
	for {
		stream, err := c.OpenUniStreamSync(c.Context())
		if err != nil {
			return err
		}
		if err = frame(stream, in); err != nil {
			return err
		}
		if err = stream.Close(); err != nil {
			return err
		}
	}
}

func receive(in io.Reader, out io.Writer) error {
	var o offer
	if err := json.NewDecoder(io.LimitReader(in, 4096)).Decode(&o); err != nil {
		return err
	}
	sock, err := packet(o.Peer, o.Host)
	if err != nil {
		return err
	}
	defer sock.Close()
	return connect(sock, o, out)
}

func connect(sock net.PacketConn, o offer, out io.Writer) error {
	if len(o.Token) != 32 || o.Port < 1 || o.Port > 65535 {
		return invalid
	}
	cert, err := x509.ParseCertificate(o.Certificate)
	if err != nil {
		return err
	}
	roots := x509.NewCertPool()
	roots.AddCert(cert)
	ctx, cancel := context.WithTimeout(context.Background(), setup)
	defer cancel()
	c, err := quic.Dial(ctx, sock, &net.UDPAddr{IP: o.Host, Port: o.Port}, &tls.Config{
		MinVersion: tls.VersionTLS13, NextProtos: []string{protocol}, ServerName: o.Host.String(), RootCAs: roots}, config())
	if err != nil {
		return err
	}
	defer c.CloseWithError(0, "")
	auth, err := c.OpenStreamSync(ctx)
	if err != nil {
		return err
	}
	auth.SetDeadline(time.Now().Add(setup))
	if _, err = auth.Write(o.Token); err != nil {
		return err
	}
	if err = auth.Close(); err != nil {
		return err
	}
	var ready [1]byte
	if _, err = io.ReadFull(auth, ready[:]); err != nil || ready[0] != 'Q' {
		return invalid
	}
	if _, err = out.Write(ready[:]); err != nil {
		return err
	}
	for {
		stream, err := c.AcceptUniStream(c.Context())
		if err != nil {
			return err
		}
		if err = frame(out, stream); err != nil {
			return err
		}
		var extra [1]byte
		if n, err := stream.Read(extra[:]); n != 0 || err != io.EOF {
			return invalid
		}
	}
}

func main() {
	if len(os.Args) != 2 {
		os.Exit(2)
	}
	var err error
	switch os.Args[1] {
	case "send":
		fields := strings.Fields(os.Getenv("SSH_CONNECTION"))
		if len(fields) != 4 {
			os.Exit(2)
		}
		err = send(os.Stdin, os.Stdout, net.ParseIP(fields[2]), net.ParseIP(fields[0]))
	case "receive":
		err = receive(os.Stdin, os.Stdout)
	default:
		os.Exit(2)
	}
	if err != nil && err != io.EOF {
		os.Exit(1)
	}
}
