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
	ans := 0
	for scanner.Scan() {
		earlierTrees := make([]int, 0, len(scanner.Bytes()))
		for j, ch := range scanner.Bytes() {
			i := len(grid)
			if ch == '#' {
				for _, j0 := range earlierTrees {
					i0 := i - (j - j0)
					if i0 < 0 {
						continue
					}
					if (grid[i0][j0] == '#') && (grid[i0][j] == '#') {
						ans++
					}
				}
				earlierTrees = append(earlierTrees, j)
			}
		}
		grid = append(grid, bytes.Clone(scanner.Bytes()))
	}
	return ans
}

func part2(data []byte) any {
	scanner := bufio.NewScanner(bytes.NewReader(data))
	grid := make([][]byte, 0)
	trees := make([]coord, 0)
	ans := 0
	for scanner.Scan() {
		i := len(grid)
		for j, ch := range scanner.Bytes() {
			if ch == '#' {
				for _, t := range trees {
					if t.y >= j {
						continue
					}
					sideL := j - t.y
					sideU := i - t.x
					i1, j1 := t.x-sideL, t.y+sideU
					i2, j2 := i-sideL, j+sideU
					if (0 > min(i1, i2, j1, j2)) || (j2 >= len(scanner.Bytes())) {
						continue
					}
					if grid[i1][j1] == '#' && grid[i2][j2] == '#' {
						ans++
					}
				}
				trees = append(trees, coord{i, j})
			}
		}
		grid = append(grid, bytes.Clone(scanner.Bytes()))
	}
	return ans
}
