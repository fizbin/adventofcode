package main

import (
	"flag"
	"fmt"
	"log"
	"os"
	"regexp"
	"strconv"
	"strings"
)

var infile = flag.String("i", "../aoc5.in", "input file")

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	buttons := parseInput(data)
	fmt.Println("p1:", part1(buttons))
	fmt.Println("p2:", part2(buttons))
}

func parseInput(data []byte) []func(int) int {
	parser1 := regexp.MustCompile(`\[([^][]*)\]`)
	ans := make([]func(int) int, 0)
	for _, buttonGuts := range parser1.FindAllStringSubmatch(string(data), -1) {
		if buttonGuts[1] == "oct" {
			ans = append(ans, func(n int) int {
				v, _ := strconv.Atoi(fmt.Sprintf("%o", n))
				return v
			})
		} else if buttonGuts[1] == "bksp" {
			ans = append(ans, func(n int) int { return n / 10 })
		} else if buttonGuts[1][0] == '*' {
			factor, _ := strconv.Atoi(buttonGuts[1][1:])
			ans = append(ans, func(n int) int { return n * factor })
		} else if buttonGuts[1][0] == '/' {
			factor, _ := strconv.Atoi(buttonGuts[1][1:])
			ans = append(ans, func(n int) int { return n / factor })
		} else if strings.Contains(buttonGuts[1], "->") {
			split := strings.Split(buttonGuts[1], "->")
			ans = append(ans, func(i int) int {
				newStr := strings.ReplaceAll(fmt.Sprint(i), split[0], split[1])
				v, _ := strconv.Atoi(newStr)
				return v
			})
		} else {
			v, err := strconv.Atoi(buttonGuts[1])
			if err != nil {
				panic("Bad button " + buttonGuts[0])
			}
			ans = append(ans, func(i int) int { return 10*i + v })
		}
	}
	return ans
}

func part1(buttons []func(int) int) any {
	found := make(map[int]bool)
	ans := 0
	for _, b1 := range buttons {
		for _, b2 := range buttons {
			for _, b3 := range buttons {
				n := b1(b2(b3(0)))
				if !found[n] {
					ans += n
				}
				found[n] = true
			}
		}
	}
	return ans
}

func part2(buttons []func(int) int) any {
	ans := 0
	found := make(map[int]bool)
	border := []int{0}
	for len(border) > 0 {
		working := border
		border = make([]int, 0, len(border)*2)
		for _, v := range working {
			for _, button := range buttons {
				n := button(v)
				if n <= 9999 {
					if !found[n] {
						ans += n
						border = append(border, n)
					}
					found[n] = true
				}
			}
		}
	}
	return ans
}
