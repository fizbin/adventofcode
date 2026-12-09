package main

import (
	"bufio"
	"bytes"
	"flag"
	"fmt"
	"log"
	"os"
	"regexp"
	"strconv"
)

var infile = flag.String("i", "../aoc7.in", "input file")

const (
	ExactRule = iota
	RelativeRule
	BetweenRule
)

type Point struct{ x, y int }

type PtInfo struct {
	ruleType            int
	name1, name2, name3 string
	offset              Point
}

func main() {
	flag.Parse()

	data, err := os.ReadFile(*infile)
	if err != nil {
		log.Fatal("Couldn't open file: {}", err)
	}
	rules := make([]PtInfo, 0)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	for scanner.Scan() {
		rules = append(rules, parseLine(scanner.Text()))
	}
	fmt.Println("p1:", part1(rules))
	fmt.Println("p2:", part2(rules))
}

func parseLine(line string) PtInfo {
	retval := PtInfo{}
	parser := regexp.MustCompile(`(\w+) is at (-?\d+),(-?\d+)|(\w+) is ([-+]\d+),([-+]\d+) from (\w+)|(\w+) is between (\w+) and (\w+)`)
	m := parser.FindStringSubmatch(line)
	if m[1] != "" {
		retval.ruleType = ExactRule
		retval.name1 = m[1]
		retval.offset.x, _ = strconv.Atoi(m[2])
		retval.offset.y, _ = strconv.Atoi(m[3])
	} else if m[4] != "" {
		retval.ruleType = RelativeRule
		retval.name1 = m[4]
		retval.offset.x, _ = strconv.Atoi(m[5])
		retval.offset.y, _ = strconv.Atoi(m[6])
		retval.name2 = m[7]
	} else {
		retval.ruleType = BetweenRule
		retval.name1 = m[8]
		retval.name2 = m[9]
		retval.name3 = m[10]
	}
	return retval
}

func runRule(world map[string]Point, rule PtInfo) {
	switch rule.ruleType {
	case ExactRule:
		world[rule.name1] = rule.offset
	case RelativeRule:
		if ref, ok := world[rule.name2]; ok {
			world[rule.name1] = Point{ref.x + rule.offset.x, ref.y + rule.offset.y}
		}
		if ref, ok := world[rule.name1]; ok {
			world[rule.name2] = Point{ref.x - rule.offset.x, ref.y - rule.offset.y}
		}
	case BetweenRule:
		refM, okM := world[rule.name1]
		refA, okA := world[rule.name2]
		refB, okB := world[rule.name3]
		if okA && okB {
			world[rule.name1] = Point{(refA.x + refB.x) / 2, (refA.y + refB.y) / 2}
		} else if okM && okB {
			world[rule.name2] = Point{2*refM.x - refB.x, 2*refM.y - refB.y}
		} else if okM && okA {
			world[rule.name3] = Point{2*refM.x - refA.x, 2*refM.y - refA.y}
		}
	}
}

func part1(refRules []PtInfo) any {
	world := make(map[string]Point)
	rules := refRules
	for world["SHOVEL"] == (Point{}) {
		working := rules
		rules = nil
		for _, r := range working {
			prelen := len(world)
			runRule(world, r)
			if len(world) == prelen {
				rules = append(rules, r)
			}
		}
	}
	ans := world["SHOVEL"]
	return fmt.Sprintf("%d,%d", ans.x, ans.y)
}

func runAllRules(rules []PtInfo) ([]PtInfo, map[string]Point) {
	world := make(map[string]Point)
	pworldlen := 1
	for len(world) != pworldlen {
		pworldlen = len(world)
		working := rules
		rules = nil
		for _, r := range working {
			prelen := len(world)
			runRule(world, r)
			if len(world) == prelen {
				rules = append(rules, r)
			}
		}
	}
	for nom, loc := range world {
		rules = append(rules, PtInfo{ruleType: ExactRule, name1: nom, offset: loc})
	}
	return rules, world
}

// return value is name -> component and name -> relative offset inside component
func connectedRelativeComponents(rules []PtInfo) (map[string]string, map[string]Point) {
	workingClasses := make(map[string]string)
	workingClassesI := make(map[string][]string)
	workingOffsets := make(map[string]Point)
	for _, rule := range rules {
		switch rule.ruleType {
		case ExactRule:
			workingClasses[rule.name1] = "___"
			workingOffsets[rule.name1] = rule.offset
			workingClassesI["___"] = append(workingClassesI["___"], rule.name1)
			delete(workingClassesI, rule.name1)
		default:
			if _, ok := workingClasses[rule.name1]; !ok {
				workingClasses[rule.name1] = rule.name1
				workingClassesI[rule.name1] = []string{rule.name1}
			}
			if _, ok := workingClasses[rule.name2]; !ok {
				workingClasses[rule.name2] = rule.name2
				workingClassesI[rule.name2] = []string{rule.name2}
			}
			if _, ok := workingClasses[rule.name3]; !ok {
				workingClasses[rule.name3] = rule.name3
				workingClassesI[rule.name3] = []string{rule.name3}
			}
		}
	}
	delete(workingClasses, "")
	delete(workingClassesI, "")
	done := false
	for !done {
		done = true
		for _, rule := range rules {
			if rule.ruleType != RelativeRule {
				continue
			}
			if workingClasses[rule.name1] != workingClasses[rule.name2] {
				done = false
				// logic: absorb the class name1 is in into the call name2 is in
				newClass := workingClasses[rule.name2]
				oldClass := workingClasses[rule.name1]
				aOffsetInClass := workingOffsets[rule.name1]
				bOffsetInClass := workingOffsets[rule.name2]
				classOffset := Point{
					bOffsetInClass.x + rule.offset.x - aOffsetInClass.x,
					bOffsetInClass.y + rule.offset.y - aOffsetInClass.y}
				for _, aSibling := range workingClassesI[oldClass] {
					curoff := workingOffsets[aSibling]
					workingOffsets[aSibling] = Point{curoff.x + classOffset.x, curoff.y + classOffset.y}
					workingClasses[aSibling] = newClass
				}
				workingClassesI[newClass] = append(workingClassesI[newClass], workingClassesI[oldClass]...)
				delete(workingClassesI, oldClass)
			}
		}
	}
	return workingClasses, workingOffsets
}

func moreRelativeRules(rules []PtInfo) []PtInfo {
	relClasses, relOffsets := connectedRelativeComponents(rules)
	retRules := make([]PtInfo, 0)
	discardedRuleIdx := make(map[int]bool)
	for i := 0; i < len(rules); i++ {
		rule1 := rules[i]
		if discardedRuleIdx[i] || rule1.ruleType != BetweenRule {
			continue
		}
		for j := i + 1; j < len(rules); j++ {
			rule2 := rules[j]
			if discardedRuleIdx[j] || rule2.ruleType != BetweenRule {
				continue
			}
			// now attempt to match two classes. In a between rule, I name
			// the points "M, A, B" for "mid", "A", "B"
			m1Class := relClasses[rule1.name1]
			m2Class := relClasses[rule2.name1]
			a1Class := relClasses[rule1.name2]
			a2Class := relClasses[rule2.name2]
			b1Class := relClasses[rule1.name3]
			b2Class := relClasses[rule2.name3]
			m1Offset := relOffsets[rule1.name1]
			m2Offset := relOffsets[rule2.name1]
			a1Offset := relOffsets[rule1.name2]
			a2Offset := relOffsets[rule2.name2]
			b1Offset := relOffsets[rule1.name3]
			b2Offset := relOffsets[rule2.name3]
			if ((a1Class == a2Class) && (b1Class == b2Class)) || ((b1Class == a2Class) && (a1Class == b2Class)) {
				// So the two reference points in each rule are at known displacements
				// from each other.
				// We can therefore derive the relative distance betwen M1 and M2
				distX := (a1Offset.x - a2Offset.x + b1Offset.x - b2Offset.x) / 2
				distY := (a1Offset.y - a2Offset.y + b1Offset.y - b2Offset.y) / 2
				retRules = append(retRules, PtInfo{
					ruleType: RelativeRule,
					name1:    rule1.name1,
					name2:    rule2.name1,
					offset:   Point{distX, distY}})
				discardedRuleIdx[j] = true
				continue
			}
			if m1Class == m2Class {
				// We know the relative offset of M points and can derive the
				// relative offset of one ref. point given the other
				relMOffset := Point{m1Offset.x - m2Offset.x, m1Offset.y - m2Offset.y}
				if a1Class == a2Class {
					distX := 2*relMOffset.x - (a1Offset.x - a2Offset.x)
					distY := 2*relMOffset.y - (a1Offset.y - a2Offset.y)
					retRules = append(retRules, PtInfo{
						ruleType: RelativeRule,
						name1:    rule1.name3,
						name2:    rule2.name3,
						offset:   Point{distX, distY}})
					discardedRuleIdx[j] = true
					continue
				}
				if b1Class == b2Class {
					distX := 2*relMOffset.x - (b1Offset.x - b2Offset.x)
					distY := 2*relMOffset.y - (b1Offset.y - b2Offset.y)
					retRules = append(retRules, PtInfo{
						ruleType: RelativeRule,
						name1:    rule1.name2,
						name2:    rule2.name2,
						offset:   Point{distX, distY}})
					discardedRuleIdx[j] = true
					continue
				}
				if a1Class == b2Class {
					distX := 2*relMOffset.x - (a1Offset.x - b2Offset.x)
					distY := 2*relMOffset.y - (a1Offset.y - b2Offset.y)
					retRules = append(retRules, PtInfo{
						ruleType: RelativeRule,
						name1:    rule1.name3,
						name2:    rule2.name2,
						offset:   Point{distX, distY}})
					discardedRuleIdx[j] = true
					continue
				}
				if b1Class == a2Class {
					distX := 2*relMOffset.x - (b1Offset.x - a2Offset.x)
					distY := 2*relMOffset.y - (b1Offset.y - a2Offset.y)
					retRules = append(retRules, PtInfo{
						ruleType: RelativeRule,
						name1:    rule1.name2,
						name2:    rule2.name3,
						offset:   Point{distX, distY}})
					discardedRuleIdx[j] = true
					continue
				}
			}
		}
	}
	for idx, rule := range rules {
		if !discardedRuleIdx[idx] {
			retRules = append(retRules, rule)
		}
	}
	return retRules
}

func part2(rules []PtInfo) any {
	repcount := 0
	for {
		repcount++
		if repcount > 5 {
			panic("Bad loop")
		}
		var world map[string]Point
		rules = moreRelativeRules(rules)
		rules, world = runAllRules(rules)
		if xloc, ok := world["X"]; ok {
			return fmt.Sprintf("%d,%d", xloc.x, xloc.y)
		}
	}
}
