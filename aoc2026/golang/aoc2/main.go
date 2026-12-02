package main

import (
	"bufio"
	"bytes"
	"flag"
	"fmt"
	"log"
	"os"
	"strings"
)

var infile = flag.String("i", "../aoc2.in", "input file")

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	fmt.Println("p1:", part1(data))
	fmt.Println("p2:", part2(data))
}

func move(current, target int) int {
	return 6 - (12+current-target)%6
}

func part1(data []byte) any {
	scanner := bufio.NewScanner(bytes.NewReader(data))
	scanner.Scan()
	dataIdx := make([]int, len(scanner.Bytes()))
	for idx, ch := range scanner.Bytes() {
		dataIdx[idx] = strings.Index("roygbv", string([]byte{ch}))
	}
	ans := 0
	for _, off := range dataIdx {
		ans += move(ans, off)
	}
	return ans
}

func part2(data []byte) any {
	scanner := bufio.NewScanner(bytes.NewReader(data))
	scanner.Scan()
	dataIdx := make([]int, len(scanner.Bytes()))
	for idx, ch := range scanner.Bytes() {
		dataIdx[idx] = strings.Index("roygbv", string([]byte{ch}))
	}
	histo := make(map[int]int)
	for _, off := range dataIdx {
		histo[off] += 1
	}
	ans := 0
	ptarget := 0
	for _, target := range []int{0, 5, 4, 3, 2, 1} {
		if histo[target] > 0 {
			ans += move(ptarget, target)
			ans += 6 * (histo[target] - 1)
			ptarget = target
		}
	}
	return ans
}
