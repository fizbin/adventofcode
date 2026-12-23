package main

import (
	"bufio"
	"bytes"
	"cmp"
	"flag"
	"fmt"
	"log"
	"os"
	"regexp"
	"runtime/pprof"
	"strconv"
)

var cpuprofile = flag.String("cpuprofile", "", "write cpu profile to file")
var infile = flag.String("i", "../aoc11.in", "input file")

type instr struct {
	negate     bool
	shift      int
	ifOrdering int
	ifLimit    int
}

func parseInput(data []byte) []instr {
	parser := regexp.MustCompile(`acc = *(?:acc *\+ *(-?\d+)|(-?\d+) *- *acc) *(?:if acc *< *(-?\d+)|if acc *> *(-?\d+))?\s*`)
	retval := make([]instr, 0)
	scanner := bufio.NewScanner(bytes.NewReader(data))
	for scanner.Scan() {
		m := parser.FindStringSubmatch(scanner.Text())
		working := instr{}
		if m[1] != "" {
			val, _ := strconv.Atoi(m[1])
			working.shift = val
			working.negate = false
		} else if m[2] != "" {
			val, _ := strconv.Atoi(m[2])
			working.shift = val
			working.negate = true
		}
		if m[3] != "" {
			val, _ := strconv.Atoi(m[3])
			working.ifOrdering = -1
			working.ifLimit = val
		} else if m[4] != "" {
			val, _ := strconv.Atoi(m[4])
			working.ifOrdering = 1
			working.ifLimit = val
		}
		retval = append(retval, working)
	}
	return retval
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
	world := parseInput(data)
	fmt.Println("p1:", part1(world))
	fmt.Println("p2:", part2(world))
}

func part1(w []instr) int {
	acc := 2026
	for _, op := range w {
		if op.ifOrdering != 0 && cmp.Compare(acc, op.ifLimit) != op.ifOrdering {
			continue
		}
		if op.negate {
			acc = -acc
		}
		acc += op.shift
	}
	return acc
}

type accSet struct {
	minVal                  int
	maxVal                  int
	count                   int
	leftNegate, rightNegate bool
	leftShift, rightShift   int
	left, right             *accSet
}

func (p *accSet) xform(negate bool, shift int) *accSet {
	if p.count == 0 {
		return p
	}
	if p.count == 1 {
		val := p.minVal
		if negate {
			val = -val
		}
		val += shift
		return &accSet{minVal: val, maxVal: val, count: 1}
	}
	if negate {
		return &accSet{
			minVal:      shift - p.maxVal,
			maxVal:      shift - p.minVal,
			count:       p.count,
			leftNegate:  !p.rightNegate,
			rightNegate: !p.leftNegate,
			leftShift:   shift - p.rightShift,
			rightShift:  shift - p.leftShift,
			left:        p.right,
			right:       p.left,
		}
	}
	return &accSet{
		minVal:      shift + p.minVal,
		maxVal:      shift + p.maxVal,
		count:       p.count,
		leftNegate:  p.leftNegate,
		rightNegate: p.rightNegate,
		leftShift:   shift + p.leftShift,
		rightShift:  shift + p.rightShift,
		left:        p.left,
		right:       p.right,
	}
}

// turns into (< limit, >= limit)
func (p *accSet) splitAt(limit int) (*accSet, *accSet) {
	if p.count == 0 {
		return p, p
	}
	if p.maxVal < limit {
		return p, &accSet{}
	}
	if limit <= p.minVal {
		return &accSet{}, p
	}
	nl := p.left.xform(p.leftNegate, p.leftShift)
	nr := p.right.xform(p.rightNegate, p.rightShift)
	if limit <= nr.minVal {
		nll, nlr := nl.splitAt(limit)
		return nll, merge(nlr, nr)
	}
	nrl, nrr := nr.splitAt(limit)
	return merge(nl, nrl), nrr
}

func merge(a, b *accSet) *accSet {
	if a.count == 0 {
		return b
	}
	if b.count == 0 {
		return a
	}
	if a.maxVal < b.minVal {
		return &accSet{
			minVal: a.minVal,
			maxVal: b.maxVal,
			count:  a.count + b.count,
			left:   a,
			right:  b,
		}
	}
	if b.maxVal < a.minVal {
		return &accSet{
			minVal: b.minVal,
			maxVal: a.maxVal,
			count:  a.count + b.count,
			left:   b,
			right:  a,
		}
	}
	if a.count == 1 && b.count == 1 {
		if a.minVal == b.minVal {
			return a
		}
		panic("Can't happen")
	}
	if a.count == 1 {
		return merge(b, a)
	}
	// so now we know a has non-nil left and right
	retval := accSet{
		minVal: min(a.minVal, b.minVal),
		maxVal: max(a.maxVal, b.maxVal),
	}
	splitValr := a.right.minVal
	if a.rightNegate {
		splitValr = -a.right.maxVal
	}
	splitValr += a.rightShift
	splitVall := a.left.maxVal
	if a.leftNegate {
		splitVall = -a.left.minVal
	}
	splitVall += a.leftShift
	bl, br := b.splitAt((splitVall + splitValr + 1) / 2)
	if bl.count == 0 {
		nr := merge(br, a.right.xform(a.rightNegate, a.rightShift))
		retval.count = a.left.count + nr.count
		retval.left, retval.leftNegate, retval.leftShift = a.left, a.leftNegate, a.leftShift
		retval.right = nr
		return &retval
	}
	if br.count == 0 {
		nl := merge(bl, a.left.xform(a.leftNegate, a.leftShift))
		retval.count = nl.count + a.right.count
		retval.right, retval.rightNegate, retval.rightShift = a.right, a.rightNegate, a.rightShift
		retval.left = nl
		return &retval
	}
	nr := merge(br, a.right.xform(a.rightNegate, a.rightShift))
	nl := merge(bl, a.left.xform(a.leftNegate, a.leftShift))
	retval.count = nl.count + nr.count
	retval.left = nl
	retval.right = nr
	return &retval
}

func part2(w []instr) int {
	acc := &accSet{minVal: 2026, maxVal: 2026, count: 1}
	for i := len(w); i > 0; i-- {
		instr := w[i-1]
		var prev *accSet
		if instr.negate {
			prev = acc.xform(true, instr.shift)
		} else {
			prev = acc.xform(false, -instr.shift)
		}
		preserved := &accSet{}
		if instr.ifOrdering < 0 {
			_, preserved = acc.splitAt(instr.ifLimit)
			prev, _ = prev.splitAt(instr.ifLimit)
		} else if instr.ifOrdering > 0 {
			preserved, _ = acc.splitAt(instr.ifLimit + 1)
			_, prev = prev.splitAt(instr.ifLimit + 1)
		}
		acc = merge(preserved, prev)
	}
	return acc.count
}
