package main

import (
	"bufio"
	"bytes"
	"flag"
	"fmt"
	"log"
	"os"
	"runtime/pprof"
	"slices"
)

var cpuprofile = flag.String("cpuprofile", "", "write cpu profile to file")
var infile = flag.String("i", "../aoc9.in", "input file")

// directions:
//    2
//   1.8
//    4
//
// Idea is to store each location as bitwise or of directions you can trace to
// from there. So "." (accepts trace from any direction) is 15, "#" is 0, and
// "L" is 10, etc. Directions are chosen so that (8 / dir) means "opposite direction"

type point struct{ x, y int }
type world struct {
	grid          []byte
	height, width int
}

var nameToTraced map[byte]byte
var __dirToDelta []point
var tracedToCost map[byte]int

func init() {
	nameToTraced = make(map[byte]byte)
	nameToTraced['.'] = 15
	nameToTraced['#'] = 0
	nameToTraced['F'] = 12
	nameToTraced['J'] = 3
	nameToTraced['7'] = 5
	nameToTraced['L'] = 10
	nameToTraced['|'] = 6
	nameToTraced['-'] = 9
	__dirToDelta = make([]point, 9)
	__dirToDelta[1] = point{0, -1}
	__dirToDelta[8] = point{0, 1}
	__dirToDelta[2] = point{-1, 0}
	__dirToDelta[4] = point{1, 0}
	tracedToCost = make(map[byte]int)
	tracedToCost[6] = 2
	tracedToCost[9] = 3
	tracedToCost[12] = 5
	tracedToCost[5] = 7
	tracedToCost[10] = 11
	tracedToCost[3] = 13
}

func dirToDelta(dir byte) point {
	if dir > 8 {
		return point{}
	}
	return __dirToDelta[dir]
}

func isPlaceable(ch byte) bool {
	// bit-twiddling optimized for "given ch <= 15, are there exactly two bits on?"
	ch = (ch & 0x5) + (ch&0xA)>>1
	ch = (ch & 0x3) + (ch&0xC)>>2
	return ch == 2
}

func parseInput(data []byte) world {
	grid := make([][]byte, 0)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	for scanner.Scan() {
		line := bytes.Clone(scanner.Bytes())
		for i, ch := range line {
			line[i] = nameToTraced[ch]
		}
		grid = append(grid, bytes.Clone(line))
	}
	return world{grid: slices.Concat(grid...), height: len(grid), width: len(grid[0])}
}

func getSpot(w world, pt point) byte {
	if (pt.x < 0) || (pt.y < 0) || (pt.x >= w.height) || (pt.y >= w.width) {
		return 0
	}
	return w.grid[pt.x*w.width+pt.y]
}

func setSpot(w world, pt point, val byte) {
	w.grid[pt.x*w.width+pt.y] = val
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
	w := parseInput(data)
	fmt.Println("p1:", part1(w))
	fmt.Println("p2:", part2(w))
}

func part1(w world) any {
	done := false
	for !done {
		done = true
		for x := range w.height {
			for y := range w.width {
				here := point{x, y}
				if getSpot(w, here) == 15 {
					traceT := byte(0)
					obsT := byte(0)
					for dir := byte(1); dir < 16; dir *= 2 {
						nb := getSpot(w, addPt(dirToDelta(dir), here))
						obsNb := 15 ^ nb
						if nb != 15 && nb&(8/dir) != 0 {
							traceT += dir
						}
						if obsNb&(8/dir) != 0 {
							obsT += dir
						}
					}
					if isPlaceable(traceT) {
						setSpot(w, here, traceT)
						done = false
					} else if isPlaceable(15 ^ obsT) {
						setSpot(w, here, 15^obsT)
						done = false
					}
				}
			}
		}
	}

	cost := 0
	for x := range w.height {
		for y := range w.width {
			ch := getSpot(w, point{x, y})
			// pch := byte(32)
			// for ; pch < 128; pch++ {
			// 	if nameToTraced[pch] == ch {
			// 		break
			// 	}
			// }
			// fmt.Print(string([]byte{pch}))
			cost += tracedToCost[ch] * (1 + x + 1000*y)
		}
		// fmt.Println()
	}
	return cost
}

func isLoop(w world, start point) bool {
	ch := getSpot(w, start)
	if !isPlaceable(ch) {
		return false
	}
	var dir byte
	for dir = 1; dir < 16; dir *= 2 {
		if dir&ch != 0 {
			break
		}
	}

	there := addPt(start, dirToDelta(dir))
	for isPlaceable(getSpot(w, there)) && there != start {
		dir = getSpot(w, there) ^ (8 / dir)
		there = addPt(there, dirToDelta(dir))
	}
	return (there == start)
}

func part2(w world) any {
	var dots []point
	nextCh := func(ch byte) byte {
		switch ch { // 15 (.) -> 3 -> 5 -> 6 -> 9 -> 10 -> 12 -> 15
		case 15:
			return 3
		case 3:
			return 5
		case 5:
			return 6
		case 6:
			return 9
		case 9:
			return 10
		case 10:
			return 12
		case 12:
			return 15
		default:
			{
				panic(fmt.Sprint("Unexpected dot contents ", ch))
			}
		}
	}
	for x := range w.height {
		for y := range w.width {
			ch := getSpot(w, point{x, y})
			if ch == 15 {
				dots = append(dots, point{x, y})
			}
		}
	}
	dotidx := 0
newdot:
	for dotidx < len(dots) {
		here := dots[dotidx]
		ch := getSpot(w, here)
		nch := nextCh(ch)
		setSpot(w, here, nch)
		if nch == 15 {
			dotidx--
			continue
		}
		for dir := byte(1); dir < 16; dir *= 2 {
			them := getSpot(w, addPt(here, dirToDelta(dir)))
			if them == 15 {
				continue
			}
			if (((8 / dir) & them) == 0) != (nch&dir == 0) {
				continue newdot
			}
		}
		if dotidx < len(dots)-1 && isLoop(w, here) {
			continue
		}
		dotidx++
	}

	cost := 0
	for x := range w.height {
		for y := range w.width {
			ch := getSpot(w, point{x, y})
			cost += tracedToCost[ch] * (1 + x + 1000*y)
		}
	}
	return cost
}
