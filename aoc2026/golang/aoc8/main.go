package main

import (
	"flag"
	"fmt"
	"log"
	"math"
	"os"
	"regexp"
	"strconv"
)

var infile = flag.String("i", "../aoc8.in", "input file")

func parseInput(data []byte) (string, int, int) {
	parser := regexp.MustCompile(`Seed: (\S+)\nPassword start: (\d+)\nPassword length: (\d+)`)
	m := parser.FindStringSubmatch(string(data))
	seed := m[1]
	pstart, _ := strconv.Atoi(m[2])
	plength, _ := strconv.Atoi(m[3])
	return seed, pstart, plength
}

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	seed, pstart, plength := parseInput(data)
	fmt.Println("p1:", part1(seed, pstart, plength))
	fmt.Println("p2:", part2(seed, pstart, plength))
}

func findTriangleBase(target int) int {
	start := int(math.Floor(math.Sqrt(float64(target)*2.0))) - 5
	start = max(start, 0)
	for ; (start*(start+1))/2 < target; start++ {
	}
	return start
}

func part1(seed string, pstart, plength int) any {
	seedBytes := []byte(seed)
	endloc := pstart + plength
	holder := make([]byte, 0, endloc+1+findTriangleBase(endloc))
	holder = append(holder, seedBytes...)
	move := 0
	for len(holder) < endloc {
		move++
		for j := 2*move - 2; j >= move-1; j-- {
			holder = append(holder, holder[j])
		}
	}
	return string(holder[pstart-1 : pstart+plength-1])
}

func getPChar(seed []byte, loc int) byte {
	if loc < len(seed) {
		return seed[loc]
	}
	stepNum := findTriangleBase(loc - len(seed) + 1)
	stepEnd := len(seed) + (stepNum*(stepNum+1))/2
	return getPChar(seed, stepEnd+stepNum-loc-2)
}

func part2(seed string, pstart, plength int) any {
	rpstart := pstart + 100000000000000
	seedBytes := []byte(seed)
	holder := make([]byte, 0, plength+1)
	for idx := range plength {
		holder = append(holder, getPChar(seedBytes, rpstart+idx-1))
	}
	return string(holder)
}
