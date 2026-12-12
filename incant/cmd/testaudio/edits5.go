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

const edits5PerPhrase = 6

var edits5Rectangles = []string{"rectangle kill", "rectangle copy", "rectangle yank", "rectangle open",
	"rectangle clear", "rectangle type", "rectangle mark", "rectangle number"}

// writeEdits5Script covers the rectangle commands and registers, read
// and written by bring.
func writeEdits5Script() error {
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
			return pick(g.Slots["color"]) + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["letter"])
	}
	register := func() string { return "register " + pick(g.Slots["letter"]) }
	var phrases []string
	for range edits5PerPhrase {
		phrases = append(phrases, edits5Rectangles...)
		phrases = append(phrases, "bring "+hat()+" to "+register(), "bring this to "+register(),
			"bring "+register()+" "+pick(g.Slots["position"])+" "+hat(), "bring "+register()+" to this")
	}
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	var cmds []testset.Command
	for _, p := range phrases {
		if _, ok := parser.Parse(p); !ok {
			return fmt.Errorf("edits5 script: %q is not a command", p)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "edits5-script.json"), append(data, '\n'), 0o644)
}
