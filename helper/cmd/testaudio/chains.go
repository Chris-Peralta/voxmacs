package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/testset"
)

const chainsSize = 300

// writeChainsScript writes utterances of two and three commands sampled
// from the awake grammar, half of them actions on a target, with the
// separator between commands one time in two, and wherever the grammar
// requires it.
func writeChainsScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	v := g.Vocabulary("awake", g.Wake.Phrase)
	if v.Chain == nil {
		return fmt.Errorf("chains script: the awake vocabulary does not chain")
	}
	m, err := grammar.NewMatcher(v)
	if err != nil {
		return err
	}
	parser, err := grammar.NewParser(g, "awake", g.Wake.Phrase)
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	command := func(last bool) (string, error) {
		if r.Intn(2) == 0 {
			actions := g.Slots["action"]
			if p, ok := m.Sample(r, "action", actions[r.Intn(len(actions))]); ok {
				return p, nil
			}
		}
		if p, ok := m.SampleCommand(r, !last); ok {
			return p, nil
		}
		return "", fmt.Errorf("chains script: no command to sample")
	}
	var cmds []testset.Command
	for range chainsSize {
		n := 2 + r.Intn(2)
		var parts []string
		for i := range n {
			p, err := command(i == n-1)
			if err != nil {
				return err
			}
			joined := append(slices.Clone(parts), p)
			if c, ok := m.Match(strings.Join(joined, " ")); i > 0 && (r.Intn(2) == 0 || !ok || len(c.Commands) != i+1) {
				parts = append(parts, v.Chain.Separator)
			}
			parts = append(parts, p)
		}
		text := strings.Join(parts, " ")
		if _, ok := parser.Parse(text); !ok {
			return fmt.Errorf("chains script: %q is not a command", text)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "chains-script.json"), append(data, '\n'), 0o644)
}
