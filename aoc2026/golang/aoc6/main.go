package main

import (
	"bufio"
	"bytes"
	"flag"
	"fmt"
	"log"
	"os"
	"strconv"
	"strings"
)

var infile = flag.String("i", "../aoc6.in", "input file")

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	graph := make(map[int][]int)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	for scanner.Scan() {
		splitTop := strings.Split(scanner.Text(), "-")
		top, _ := strconv.Atoi(splitTop[0])
		for _, tgtS := range strings.Split(splitTop[1], ",") {
			tgt, _ := strconv.Atoi(tgtS)
			graph[top] = append(graph[top], tgt)
			graph[tgt] = append(graph[tgt], top)
		}
	}
	fmt.Println("p1:", part1(graph))
	fmt.Println("p2:", part2(graph))
}

func distMap(graph map[int][]int, start int) map[int]int {
	retval := make(map[int]int)
	border := []int{start}
	retval[start] = 0
	d := 0
	for len(border) > 0 {
		d++
		working := border
		border = make([]int, 0, len(working))
		for _, pt := range working {
			for _, nbr := range graph[pt] {
				if _, ok := retval[nbr]; !ok {
					retval[nbr] = d
					border = append(border, nbr)
				}
			}
		}
	}
	return retval
}

func part1(graph map[int][]int) any {
	corners := make([]int, 0)
	for s, nbs := range graph {
		if len(nbs) == 2 {
			corners = append(corners, s)
		}
	}
	if len(corners) != 4 {
		panic(fmt.Sprint("Needed exactly 4 corners", corners))
	}
	corner_dists := []map[int]int{distMap(graph, corners[0]),
		distMap(graph, corners[1]),
		distMap(graph, corners[2]),
		distMap(graph, corners[3])}
	for pt, val := range corner_dists[0] {
		if val == corner_dists[1][pt] &&
			val == corner_dists[2][pt] &&
			val == corner_dists[3][pt] {
			return pt
		}
	}
	return -1
}

type coord struct{ x, y int }

var known map[int]coord

func init() {
	known = make(map[int]coord)
	known[1] = coord{47, 30}
	known[2] = coord{29, 59}
	known[3] = coord{56, 35}
}

func intersect(a, b []coord) []coord {
	retval := make([]coord, 0, len(a))
	test := make(map[coord]bool)
	for _, bthing := range b {
		test[bthing] = true
	}
	for _, athing := range a {
		if test[athing] {
			retval = append(retval, athing)
		}
	}
	return retval
}

func manhattanCircle(center coord, radius int) []coord {
	retval := make([]coord, 0)
	for disp := range radius {
		retval = append(retval,
			coord{center.x - radius + disp, center.y + disp},
			coord{center.x + disp, center.y + radius - disp},
			coord{center.x + radius - disp, center.y - disp},
			coord{center.x - disp, center.y - radius + disp},
		)
	}
	return retval
}

func manhattan(a, b coord) int {
	retval := 0
	if a.x > b.x {
		retval += a.x - b.x
	} else {
		retval += b.x - a.x
	}
	if a.y > b.y {
		retval += a.y - b.y
	} else {
		retval += b.y - a.y
	}
	return retval
}

func part2(graph map[int][]int) any {
	corners := make([]int, 0)
	for s, nbs := range graph {
		if len(nbs) == 2 {
			corners = append(corners, s)
		}
	}
	if len(corners) != 4 {
		panic(fmt.Sprint("Needed exactly 4 corners", corners))
	}
	poss := make(map[int][]coord)
	dist_maps := make(map[int]map[int]int)
	for lid, lloc := range known {
		poss[lid] = []coord{lloc}
		dist_maps[lid] = distMap(graph, lid)
	}
	seeds := append(corners, 2026)
	for _, seed := range seeds {
		var seedPoss []coord
		for lid, lloc := range known {
			myCircle := manhattanCircle(lloc, dist_maps[lid][seed])
			if seedPoss == nil {
				seedPoss = myCircle
			} else {
				seedPoss = intersect(seedPoss, myCircle)
			}
		}
		poss[seed] = seedPoss
	}
	done := false
	for !done {
		done = true
		for idxA, a := range seeds {
			for idxB, b := range seeds {
				if idxA == idxB {
					continue
				}
				if dist_maps[a] == nil {
					dist_maps[a] = distMap(graph, a)
				}
				d := dist_maps[a][b]
				newAposs := make([]coord, 0, len(poss[a]))
				for _, aloc := range poss[a] {
					foundMatch := false
					for _, bloc := range poss[b] {
						if manhattan(aloc, bloc) == d {
							foundMatch = true
							break
						}
					}
					if foundMatch {
						newAposs = append(newAposs, aloc)
					} else {
						done = false
					}
				}
				poss[a] = newAposs
			}
		}
	}
	return fmt.Sprintf("%d,%d", poss[2026][0].x, poss[2026][0].y)
}
