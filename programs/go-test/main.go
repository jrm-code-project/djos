// The Go program of STRATEGY.md M11 step 6 (D87): goroutines, channels, the collector, timers,
// mutexes and asynchronous preemption, run by DJOS's RUN-PROGRAM under -smp 4.  It prints one
// line per part; clc-programs.lisp compares them with what the host computes.
package main

import (
	"fmt"
	"os"
	"runtime"
	"sync"
	"sync/atomic"
	"time"
)

// the concurrent prime sieve: a goroutine per prime, linked by channels
func generate(ch chan<- int) {
	for i := 2; ; i++ {
		ch <- i
	}
}

func filter(in <-chan int, out chan<- int, prime int) {
	for {
		i := <-in
		if i%prime != 0 {
			out <- i
		}
	}
}

func sieve(n int) []int {
	ch := make(chan int)
	go generate(ch)
	primes := make([]int, 0, n)
	for i := 0; i < n; i++ {
		prime := <-ch
		primes = append(primes, prime)
		next := make(chan int)
		go filter(ch, next, prime)
		ch = next
	}
	return primes
}

type node struct {
	value int
	next  *node
}

// garbage: lists built and dropped, so that the collector runs while goroutines allocate
func churn(seed, rounds int) int {
	sum := 0
	for r := 0; r < rounds; r++ {
		var list *node
		for i := 0; i < 2000; i++ {
			list = &node{value: (seed*31 + r*7 + i) % 1000, next: list}
		}
		m := make(map[int]int)
		for p := list; p != nil; p = p.next {
			m[p.value]++
		}
		sum += len(m)
	}
	return sum
}

func main() {
	start := time.Now()
	fmt.Printf("GO-CPUS %d\n", runtime.NumCPU())

	primes := sieve(500)
	fmt.Printf("GO-SIEVE %d %d\n", len(primes), primes[len(primes)-1])

	var wg sync.WaitGroup
	results := make(chan int, 16)
	for g := 0; g < 16; g++ {
		wg.Add(1)
		go func(seed int) {
			defer wg.Done()
			results <- churn(seed, 40)
		}(g)
	}
	wg.Wait()
	close(results)
	total := 0
	for r := range results {
		total += r
	}
	fmt.Printf("GO-CHURN %d\n", total)

	var mu sync.Mutex
	counter := 0
	for g := 0; g < 8; g++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			for i := 0; i < 20000; i++ {
				mu.Lock()
				counter++
				mu.Unlock()
				if i%1000 == 0 {
					runtime.Gosched()
				}
			}
		}()
	}
	wg.Wait()
	fmt.Printf("GO-MUTEX %d\n", counter)

	// timers: sleeps, a ticker and a timeout in a select
	t0 := time.Now()
	ticks := 0
	ticker := time.NewTicker(10 * time.Millisecond)
	timeout := time.After(200 * time.Millisecond)
	sleeper := make(chan bool)
	go func() {
		time.Sleep(50 * time.Millisecond)
		sleeper <- true
	}()
	slept := false
loop:
	for {
		select {
		case <-ticker.C:
			ticks++
		case slept = <-sleeper:
		case <-timeout:
			break loop
		}
	}
	ticker.Stop()
	elapsed := time.Since(t0)
	fmt.Printf("GO-TIMERS %v %v %v\n", slept, ticks >= 5, elapsed >= 200*time.Millisecond && elapsed < 5*time.Second)

	// asynchronous preemption: a goroutine spins without a call while the collector stops the
	// world, which needs the runtime's preemption signal (SIGURG) delivered to a running thread
	var stop int32
	spun := make(chan bool)
	go func() {
		for atomic.LoadInt32(&stop) == 0 {
		}
		spun <- true
	}()
	time.Sleep(10 * time.Millisecond)
	for i := 0; i < 3; i++ {
		runtime.GC()
	}
	atomic.StoreInt32(&stop, 1)
	fmt.Printf("GO-PREEMPT %v\n", <-spun)

	var stats runtime.MemStats
	runtime.ReadMemStats(&stats)
	fmt.Printf("GO-GC %v\n", stats.NumGC >= 3)
	fmt.Fprintf(os.Stderr, "go-test: %v\n", time.Since(start).Round(time.Millisecond))
	fmt.Println("GO-DONE")
}
