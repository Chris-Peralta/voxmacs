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

const familiesPerCommand = 3

// writeFamiliesScript says each command of the snapshot that
// tools/emacs-commands.sh writes, as if every family's mode were on.
func writeFamiliesScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	names, err := testset.ReadLines(filepath.Join(*commands, "testdata", "family-commands.txt"))
	if err != nil {
		return err
	}
	g.Slots["customcommand"] = names
	parser, err := meanings.NewParser(g, base.Default(), "awake")
	if err != nil {
		return err
	}
	var phrases []string
	for _, n := range names {
		for range familiesPerCommand {
			phrases = append(phrases, n)
		}
	}
	r := rand.New(rand.NewSource(*seed))
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	var cmds []testset.Command
	for _, p := range phrases {
		if _, ok := parser.Parse(p); !ok {
			return fmt.Errorf("families script: %q is not a command", p)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "families-script.json"), append(data, '\n'), 0o644)
}
