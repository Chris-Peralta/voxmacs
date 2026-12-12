package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/meanings"
	"voxmacs/helper/internal/testset"
)

var (
	rangesOrdinals    = []string{"first", "second", "third", "last", "second last"}
	rangesConnectives = []string{"past", "until", "between"}
)

// writeRangesScript covers ordinal ranges ("take first past third line
// air") and slice before a connective ("take air slice until bomb"),
// each word eight times.
func writeRangesScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	parser, err := meanings.NewParser(g, base.Default(), "awake")
	if err != nil {
		return err
	}
	hat := func() string {
		if r.Intn(2) == 0 {
			return pick(g.Slots["color"][:5]) + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["letter"])
	}
	var phrases []string
	for _, nth := range rangesOrdinals {
		for range 8 {
			other := pick(rangesOrdinals)
			for other == nth {
				other = pick(rangesOrdinals)
			}
			ends := []string{nth, other}
			if r.Intn(2) == 0 {
				ends[0], ends[1] = other, nth
			}
			p := pick(g.Slots["action"]) + " " + ends[0] + " " + pick(rangesConnectives) + " " + ends[1] + " " + pick(g.Slots["scope"])
			if r.Intn(2) == 0 {
				p += " " + hat()
			}
			phrases = append(phrases, p)
		}
	}
	for _, c := range rangesConnectives {
		for range 8 {
			switch r.Intn(4) {
			case 0:
				phrases = append(phrases, pick(g.Slots["action"])+" slice "+c+" "+hat())
			case 1:
				phrases = append(phrases, pick(g.Slots["action"])+" row "+pick(g.Slots["unit"])+" slice "+c+" "+pick(g.Slots["teen"]))
			default:
				phrases = append(phrases, pick(g.Slots["action"])+" "+hat()+" slice "+c+" "+hat())
			}
		}
	}
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	var cmds []testset.Command
	for _, p := range phrases {
		if _, ok := parser.Parse(p); !ok {
			return fmt.Errorf("ranges script: %q is not a command", p)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "ranges-script.json"), append(data, '\n'), 0o644)
}
