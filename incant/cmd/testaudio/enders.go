package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"
	"strings"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/testset"
)

const endersRounds = 5

// endersControls say "over" inside dictation with no command after it.
var endersControls = []string{
	"say turn it over to them",
	"say the game is over",
	"say we went over the plan again",
	"say hand it over when you are done",
	"sentence the rain is over now",
	"sentence read it over before lunch",
	"say look it over and tell me",
	"say think it over tonight",
}

// writeEndersScript writes dictation ended by the chain's ender and
// followed by a command sampled from the awake grammar, a third of them
// after another command (and the separator where the grammar requires
// it), and the controls.
func writeEndersScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	m, err := grammar.NewMatcher(base.Default(), g.Vocabulary("awake", base.Default()))
	if err != nil {
		return err
	}
	if !m.Chained() || base.Default().Ender == "" {
		return fmt.Errorf("enders script: the awake vocabulary has no ender")
	}
	r := rand.New(rand.NewSource(*seed))
	command := func(links bool) (string, error) {
		for range 1000 {
			if p, ok := m.SampleCommand(r, links); ok {
				if c, ok := m.Match(p); ok && len(c.Spans) == 0 && len(c.Commands) == 1 {
					return p, nil
				}
			}
		}
		return "", fmt.Errorf("enders script: no command to sample (links %v)", links)
	}
	var cmds []testset.Command
	add := func(text string, commands int) bool {
		if c, ok := m.Match(text); !ok || len(c.Commands) != commands {
			return false
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
		return true
	}
	for range endersRounds {
		for i, p := range dictationPhrases {
			ok := false
			for try := 0; try < 100 && !ok; try++ {
				after, err := command(false)
				if err != nil {
					return err
				}
				parts, n := []string{p, base.Default().Ender, after}, 2
				if i%3 == 0 {
					before, err := command(true)
					if err != nil {
						return err
					}
					parts, n = append([]string{before}, parts...), 3
					if c, ok := m.Match(strings.Join(parts, " ")); !ok || len(c.Commands) != n {
						parts = append([]string{before, base.Default().Separator}, parts[1:]...)
					}
				}
				ok = add(strings.Join(parts, " "), n)
			}
			if !ok {
				return fmt.Errorf("enders script: no command chains with %q", p)
			}
		}
	}
	for _, p := range endersControls {
		if !add(p, 1) {
			return fmt.Errorf("enders script: %q is not one command", p)
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "enders-script.json"), append(data, '\n'), 0o644)
}
