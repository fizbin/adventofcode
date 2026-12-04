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

var infile = flag.String("i", "../aoc4.in", "input file")

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	lines := make([]string, 0)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	for scanner.Scan() {
		lines = append(lines, scanner.Text())
	}
	fmt.Println("p1:", part1(lines))
	fmt.Println("p2:", part2(lines))
}

func part1(lines []string) any {
	ans := 0
	for _, barcode := range lines {
		ans += needed(barcode)
	}
	return ans
}

func part2(data []string) any {
	return needed(strings.Join(data, ""))
}

func needed(barcodeStr string) int {
	barcode := []byte(barcodeStr)
	for iLen := 1; iLen <= len(barcode); iLen++ {
		foundIt := true
		iArray := bytes.Clone(barcode[:iLen])
		for idx, ch := range barcode {
			if ch == '?' {
				continue
			}
			if iArray[idx%iLen] == '?' {
				iArray[idx%iLen] = ch
			} else if iArray[idx%iLen] != ch {
				foundIt = false
				break
			}
		}
		if foundIt {
			return iLen
		}
	}
	return -1
}
