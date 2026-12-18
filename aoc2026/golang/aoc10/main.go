package main

import (
	"bufio"
	"bytes"
	"container/heap"
	"flag"
	"fmt"
	"log"
	"os"
	"runtime/pprof"
	"slices"
)

var cpuprofile = flag.String("cpuprofile", "", "write cpu profile to file")
var infile = flag.String("i", "../aoc10.in", "input file")

// directions:
//    2
//   1.8
//    4
//
// Idea is to store each location as bitwise or of directions you can trace to
// from there. So "." (accepts trace from any direction) is 15, "#" is 0, and
// "L" is 10, etc. Directions are chosen so that (8 / dir) means "opposite direction"

type point struct{ x, y int }
type dfour struct{ up, down, left, right int }
type scenario struct {
	grid          []byte
	height, width int
	dirdists      map[point]dfour
}

type pQueueEnt[E any] struct {
	priority int
	val      E
}

type minPQ[E any] []*pQueueEnt[E]

func (pq minPQ[E]) Len() int { return len(pq) }

func (pq minPQ[E]) Less(i, j int) bool {
	// This is  minheap, so smallest gets popped
	return pq[i].priority < pq[j].priority
}

func (pq minPQ[E]) Swap(i, j int) {
	pq[i], pq[j] = pq[j], pq[i]
}

func (pq *minPQ[E]) Push(x any) {
	item := x.(*pQueueEnt[E])
	*pq = append(*pq, item)
}

func (pq *minPQ[E]) Pop() any {
	old := *pq
	n := len(old)
	item := old[n-1]
	old[n-1] = nil // don't stop the GC from reclaiming the item eventually
	*pq = old[0 : n-1]
	return item
}

func (pq *minPQ[E]) insert(priority int, item E) {
	heap.Push(pq, &pQueueEnt[E]{priority, item})
}

func init() {
}

func parseInput(data []byte) []scenario {
	retval := make([]scenario, 0)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	grid := make([][]byte, 0)
	for scanner.Scan() {
		if scanner.Text() != "" {
			grid = append(grid, bytes.Clone(scanner.Bytes()))
			continue
		}
		s := scenario{grid: slices.Concat(grid...), height: len(grid), width: len(grid[0])}
		retval = append(retval, s)
		grid = make([][]byte, 0)
	}
	if len(grid) > 0 {
		s := scenario{grid: slices.Concat(grid...), height: len(grid), width: len(grid[0])}
		retval = append(retval, s)
		grid = make([][]byte, 0)
	}

	return retval
}

func getSpot(w *scenario, pt point) byte {
	if (pt.x < 0) || (pt.y < 0) || (pt.x >= w.height) || (pt.y >= w.width) {
		return '#'
	}
	return w.grid[pt.x*w.width+pt.y]
}

type nbtype struct {
	pt    point
	dtype func(dfour) dfour
}

func getNbs(a point) []nbtype {
	return []nbtype{
		{
			point{a.x + 1, a.y},
			func(p dfour) dfour {
				return dfour{p.up, p.down + 1, p.left, p.right}
			},
		},
		{
			point{a.x - 1, a.y},
			func(p dfour) dfour {
				return dfour{p.up + 1, p.down, p.left, p.right}
			},
		},
		{
			point{a.x, a.y - 1},
			func(p dfour) dfour {
				return dfour{p.up, p.down, p.left + 1, p.right}
			},
		},
		{
			point{a.x, a.y + 1},
			func(p dfour) dfour {
				return dfour{p.up, p.down, p.left, p.right + 1}
			},
		},
	}
}

func addPt(a, b point) point {
	return point{a.x + b.x, a.y + b.y}
}

func main() {
	flag.Parse()

	if *cpuprofile != "" {
		f, err := os.Create(*cpuprofile)
		if err != nil {
			log.Fatal(err)
		}
		pprof.StartCPUProfile(f)
		defer pprof.StopCPUProfile()
	}
	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	world := parseInput(data)
	p1 := 1
	for idx := range world {
		p1 *= part1(&(world[idx]))
	}
	fmt.Println("p1:", p1)
	p2 := 1
	for idx := range world {
		a := part2(&(world[idx]))
		p2 *= a
	}
	fmt.Println("p2:", p2)
}

func part1(s *scenario) int {
	starts := make([]point, 0)
	for x := range s.height {
		for y := range s.width {
			here := point{x, y}
			if getSpot(s, here) == 'S' {
				starts = append(starts, here)
			}
		}
	}
	dsum := 0
	dists := make(map[point]int)
	dfours := make(map[point]dfour)
	for _, start := range starts {
		border := []point{start}
		dists[start] = 0
		dfours[start] = dfour{}
		rdist := -1
		for len(border) > 0 {
			working := border
			border = make([]point, 0)
			for _, pt := range working {
				ch := getSpot(s, pt)
				if ch == '#' {
					continue
				}
				dhere, ok := dists[pt]
				if !ok {
					panic("No dist!")
				}
				d4here := dfours[pt]
				if ch == '@' {
					rdist = dhere
				}
				for _, nb := range getNbs(pt) {
					ch := getSpot(s, nb.pt)
					if ch != '#' {
						oldd, ok := dists[nb.pt]
						oldd4, d4ok := dfours[nb.pt]
						newd4 := nb.dtype(d4here)
						if !ok || dhere+1 < oldd ||
							newd4.up < oldd4.up || newd4.down < oldd4.down ||
							newd4.left < oldd4.left || newd4.right < oldd4.right {
							border = append(border, nb.pt)
							if !ok || dhere+1 < oldd {
								dists[nb.pt] = dhere + 1
							}
							if d4ok {
								dfours[nb.pt] = dfour{
									min(oldd4.up, newd4.up),
									min(oldd4.down, newd4.down),
									min(oldd4.left, newd4.left),
									min(oldd4.right, newd4.right),
								}
							} else {
								dfours[nb.pt] = newd4
							}
						}
					}
				}
			}
		}
		if rdist < 0 {
			panic("Couldn't route!")
		}
		dsum += rdist
	}
	s.dirdists = dfours
	return dsum
}

func part2(s *scenario) int {
	initRobots := make([]point, 0)
	for x := range s.height {
		for y := range s.width {
			here := point{x, y}
			if getSpot(s, here) == '@' {
				initRobots = append(initRobots, here)
			}
		}
	}
	type workingT struct {
		dist   int
		robots []point
	}
	already := make(map[string]bool)
	queue := make(minPQ[workingT], 0)
	queue.insert(0, workingT{0, initRobots})
	for queue.Len() > 0 {
		pent := heap.Pop(&queue).(*pQueueEnt[workingT])
		w := &pent.val
		robots := w.robots
		dist := w.dist
		strRep := fmt.Sprint(robots)
		if already[strRep] {
			continue
		}
		already[strRep] = true
		for _, nbdir := range []point{{-1, 0}, {1, 0}, {0, -1}, {0, 1}} {
			nrobots := slices.Clone(robots)
			disttot := dfour{}
			foundOk := false
			for idx, rb := range nrobots {
				d4 := s.dirdists[rb]
				rb2 := addPt(rb, nbdir)
				if d4p2, ok := s.dirdists[rb2]; ok {
					rb = rb2
					d4 = d4p2
					foundOk = true
				}
				nrobots[idx] = rb
				disttot.up = max(disttot.up, d4.up)
				disttot.down = max(disttot.down, d4.down)
				disttot.left = max(disttot.left, d4.left)
				disttot.right = max(disttot.right, d4.right)
			}
			if foundOk {
				if disttot == (dfour{}) {
					return dist + 1
				}
				working := workingT{dist: dist + 1, robots: nrobots}
				queue.insert(
					dist+1+disttot.up+disttot.down+disttot.left+disttot.right,
					working)
			}
		}
	}
	return -1
}
