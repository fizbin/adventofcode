package main

import (
	"bufio"
	"log"
	"math"
	"os"
	"strconv"
)

func main() {
	argsWithoutProg := os.Args[1:]
	var infile string
	if len(argsWithoutProg) > 0 {
		infile = argsWithoutProg[0]
	} else {
		infile = "../aoc1.in"
	}

	file, err := os.Open(infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	defer file.Close()
	scanner := bufio.NewScanner(file)
	freq := make(map[int]int)
	for scanner.Scan() {
		val, _ := strconv.Atoi(scanner.Text())
		freq[val] += 1
	}
	if scanner.Err() != nil {
		panic(scanner.Err())
	}
	{
		mostFrequent := []int{0, 0, 0}
		mostFrequentCounts := []int{0, 0, 0}
		for id, count := range freq {
			if count > mostFrequentCounts[0] {
				mostFrequentCounts[2] = mostFrequentCounts[1]
				mostFrequentCounts[1] = mostFrequentCounts[0]
				mostFrequentCounts[0] = count
				mostFrequent[2] = mostFrequent[1]
				mostFrequent[1] = mostFrequent[0]
				mostFrequent[0] = id
			} else if count > mostFrequentCounts[1] {
				mostFrequentCounts[2] = mostFrequentCounts[1]
				mostFrequentCounts[1] = count
				mostFrequent[2] = mostFrequent[1]
				mostFrequent[1] = id
			} else if count > mostFrequentCounts[2] {
				mostFrequentCounts[2] = count
				mostFrequent[2] = id
			}
		}
		println(mostFrequent[0] * mostFrequent[1] * mostFrequent[2])
	}
	{
		leastFrequent := []int{0, 0, 0}
		leastFrequentCounts := []int{math.MaxInt, math.MaxInt, math.MaxInt}
		for id, count := range freq {
			if count < leastFrequentCounts[0] {
				leastFrequentCounts[2] = leastFrequentCounts[1]
				leastFrequentCounts[1] = leastFrequentCounts[0]
				leastFrequentCounts[0] = count
				leastFrequent[2] = leastFrequent[1]
				leastFrequent[1] = leastFrequent[0]
				leastFrequent[0] = id
			} else if count < leastFrequentCounts[1] {
				leastFrequentCounts[2] = leastFrequentCounts[1]
				leastFrequentCounts[1] = count
				leastFrequent[2] = leastFrequent[1]
				leastFrequent[1] = id
			} else if count < leastFrequentCounts[2] {
				leastFrequentCounts[2] = count
				leastFrequent[2] = id
			}
		}
		println(leastFrequent[0] * leastFrequent[1] * leastFrequent[2])
	}
}
