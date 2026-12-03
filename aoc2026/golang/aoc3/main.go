package main

import (
	"bufio"
	"bytes"
	"flag"
	"fmt"
	"log"
	"os"
)

var infile = flag.String("i", "../aoc3.in", "input file")

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	fmt.Println("p1:", part1(data))
	fmt.Println("p2:", part2(data))
}

type coord struct{ x, y int }

func part1(data []byte) any {
	scanner := bufio.NewScanner(bytes.NewReader(data))
	grid := make([][]byte, 0)
	for scanner.Scan() {
		grid = append(grid, bytes.Clone(scanner.Bytes()))
	}
	ans := 0
	gridMap := make(map[coord]byte)
	for i, row := range grid {
		for j, ch := range row {
			if ch == '#' {
				gridMap[coord{i, j}] = ch
				for side := 0; side <= min(i, j); side++ {
					if side == 0 {
						continue
					}
					if (gridMap[coord{i - side, j}] == ch) &&
						(gridMap[coord{i, j - side}] == ch) &&
						(gridMap[coord{i - side, j - side}] == ch) {
						ans++
					}
				}
			}
		}
	}
	return ans
}

func part2(data []byte) any {
	scanner := bufio.NewScanner(bytes.NewReader(data))
	grid := make([][]byte, 0)
	for scanner.Scan() {
		grid = append(grid, bytes.Clone(scanner.Bytes()))
	}
	ans := 0
	gridMap := make(map[coord]byte)
	for i, row := range grid {
		for j, ch := range row {
			if ch == '#' {
				gridMap[coord{i, j}] = ch
				for sideL := 1; sideL <= j; sideL++ {
					for sideU := range i {
						if (gridMap[coord{i - sideU, j - sideL}] == ch) &&
							(gridMap[coord{i - sideU - sideL, j - sideL + sideU}] == ch) &&
							(gridMap[coord{i - sideL, j + sideU}] == ch) {
							ans++
						}
					}
				}
			}
		}
	}
	return ans
}
