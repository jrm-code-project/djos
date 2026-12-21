// D152: a Go program on Windows's ABI under DJOS: its network poller (completion ports, overlapped WSARecv/WSASend,
// ConnectEx, AcceptEx), its timers, net/http over loopback and, given an address, HTTPS checked by CRYPT32's chains.
package main

import (
	"bufio"
	"crypto/tls"
	"fmt"
	"io"
	"net"
	"net/http"
	"os"
	"strings"
	"sync"
	"time"
)

func main() {
	l, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		fmt.Println("listen", err)
		os.Exit(1)
	}
	go func() {
		for {
			c, err := l.Accept()
			if err != nil {
				return
			}
			go func(c net.Conn) {
				defer c.Close()
				r := bufio.NewReader(c)
				for {
					line, err := r.ReadString('\n')
					if err != nil {
						return
					}
					fmt.Fprint(c, strings.ToUpper(line))
				}
			}(c)
		}
	}()
	var wg sync.WaitGroup
	answers := make([]string, 8)
	for i := range 8 {
		wg.Add(1)
		go func() {
			defer wg.Done()
			c, err := net.Dial("tcp", l.Addr().String())
			if err != nil {
				answers[i] = err.Error()
				return
			}
			defer c.Close()
			fmt.Fprintf(c, "hello %d\n", i)
			answers[i], _ = bufio.NewReader(c).ReadString('\n')
		}()
	}
	wg.Wait()
	for _, a := range answers {
		fmt.Print(a)
	}
	c, _ := net.Dial("tcp", l.Addr().String())
	c.SetReadDeadline(time.Now().Add(50 * time.Millisecond))
	_, err = c.Read(make([]byte, 10))
	fmt.Println("deadline:", err != nil && strings.Contains(err.Error(), "timeout"))
	c.Close()
	l.Close()

	http.HandleFunc("/hi", func(w http.ResponseWriter, r *http.Request) { fmt.Fprintf(w, "hi %s", r.URL.Query().Get("who")) })
	hl, _ := net.Listen("tcp", "127.0.0.1:0")
	go http.Serve(hl, nil)
	resp, err := http.Get("http://" + hl.Addr().String() + "/hi?who=djos")
	if err != nil {
		fmt.Println("get", err)
		os.Exit(1)
	}
	body, _ := io.ReadAll(resp.Body)
	fmt.Println(resp.Status, string(body))
	start := time.Now()
	time.Sleep(30 * time.Millisecond)
	fmt.Println("slept:", time.Since(start) >= 30*time.Millisecond)
	u, err := net.ListenPacket("udp", "127.0.0.1:0")
	if err != nil {
		fmt.Println("listen packet", err)
		os.Exit(1)
	}
	v, err := net.Dial("udp", u.LocalAddr().String())
	if err != nil {
		fmt.Println("dial udp", err)
		os.Exit(1)
	}
	v.Write([]byte("datagram"))
	b := make([]byte, 64)
	n, _, _ := u.ReadFrom(b)
	fmt.Println("udp:", string(b[:n]))
	if len(os.Args) > 1 {
		// HTTPS with Go's TLS, the certificate checked by the system's roots (CRYPT32's chains)
		for _, name := range []string{"localhost", "wrong.example"} {
			client := &http.Client{Transport: &http.Transport{TLSClientConfig: &tls.Config{ServerName: name}}}
			resp, err := client.Get("https://" + os.Args[1] + "/")
			if err != nil {
				fmt.Println("https", name+":", strings.Contains(err.Error(), "certificate is valid for"))
				continue
			}
			body, _ := io.ReadAll(resp.Body)
			resp.Body.Close()
			fmt.Println("https", name+":", resp.Status, resp.TLS.Version == tls.VersionTLS13, resp.TLS.PeerCertificates[0].Subject.CommonName, len(body) > 100)
		}
	}
	os.Exit(29)
}
