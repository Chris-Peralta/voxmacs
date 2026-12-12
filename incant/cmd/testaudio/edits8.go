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

// writeEdits8Script covers "phones <target>", "padding", "pad <symbol>"
// and "<formatter> <pasted>", twelve times each.
func writeEdits8Script() error {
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
	target := func() string {
		switch r.Intn(4) {
		case 0:
			return "that"
		case 1:
			return pick(g.Slots["scope"]) + " " + pick(g.Slots["letter"])
		case 2:
			return pick(g.Slots["color"][:5]) + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["letter"])
	}
	var phrases []string
	for range 12 {
		phrases = append(phrases, "phones "+target(), "padding", "pad "+pick(g.Slots["symbol"]),
			pick(g.Slots["formatter"])+" paste")
	}
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	var cmds []testset.Command
	for _, p := range phrases {
		if _, ok := parser.Parse(p); !ok {
			return fmt.Errorf("edits8 script: %q is not a command", p)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "edits8-script.json"), append(data, '\n'), 0o644)
}
