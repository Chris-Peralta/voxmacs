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

// marks2Words are the marks Emacs keeps; marks2Neighbors the letters
// most like them, said alone as hats to catch confusions.
var (
	marks2Words     = []string{"mark", "yank", "match", "problem"}
	marks2Neighbors = []string{"mike", "yard"}
)

// writeMarks2Script covers marks2Words alone, in ranges, as bring
// sources and under a scope.
func writeMarks2Script() error {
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
	var cmds []testset.Command
	add := func(text string) error {
		if _, ok := parser.Parse(text); !ok {
			return fmt.Errorf("marks2 script: %q is not a command", text)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
		return nil
	}
	hat := func() string {
		if r.Intn(2) == 0 {
			return pick(g.Slots["color"]) + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["letter"])
	}
	var phrases []string
	for _, m := range marks2Words {
		for range 12 {
			phrases = append(phrases, pick(g.Slots["action"])+" "+m)
		}
		for range 2 {
			phrases = append(phrases, "take this past "+m, "take "+m+" past "+hat(),
				"bring "+m+" "+pick(g.Slots["position"])+" "+hat(), "bring "+hat()+" "+pick(g.Slots["position"])+" "+m,
				pick(g.Slots["action"])+" "+pick(g.Slots["scope"])+" "+m)
		}
	}
	for _, n := range marks2Neighbors {
		for range 8 {
			phrases = append(phrases, pick(g.Slots["action"])+" "+n)
		}
	}
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	for _, p := range phrases {
		if err := add(p); err != nil {
			return err
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "marks2-script.json"), append(data, '\n'), 0o644)
}
