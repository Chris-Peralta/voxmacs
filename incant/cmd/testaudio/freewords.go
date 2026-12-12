package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"
	"slices"
	"strings"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/testset"
)

const freeWordsPerTemplate = 15

// freeWords are said for <word>: everyday words no vocabulary has.
var freeWords = []string{
	"banana", "carpet", "giraffe", "pencil", "orange", "tiger", "summer", "castle", "rocket", "violin",
	"honey", "jacket", "lemon", "marble", "napkin", "puzzle", "saddle", "tunnel", "wallet", "yogurt",
	"basket", "candle", "dragon", "feather", "garden", "invoice", "kitchen", "monday", "parser", "server",
}

// freePhrases are said for <text>.
var freePhrases = []string{
	"the old version", "my last email", "error message", "that function name", "the second test",
	"meeting notes", "the config file", "a better name", "the login page", "his phone number",
	"the slow query", "tomorrow morning", "the broken link", "our budget", "the first draft",
}

// writeFreeWordsScript writes phrases of testdata/freewords-templates.json,
// user commands with <word> and with <text> before more words, alone and
// before an awake command; run the bake-off with -templates on that file.
func writeFreeWordsScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	var templates []string
	data, err := os.ReadFile(filepath.Join(*commands, "testdata", "freewords-templates.json"))
	if err != nil {
		return err
	}
	if err := json.Unmarshal(data, &templates); err != nil {
		return err
	}
	g.Templates["awake"] = append(slices.Clone(g.Templates["awake"]), templates...)
	m, err := grammar.NewMatcher(base.Default(), g.Vocabulary("awake", base.Default()))
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	var cmds []testset.Command
	for _, t := range templates {
		for i := range freeWordsPerTemplate {
			text := strings.NewReplacer("<word>", freeWords[r.Intn(len(freeWords))],
				"<text>", freePhrases[r.Intn(len(freePhrases))]).Replace(t)
			commands := 1
			if i%3 == 0 {
				after, ok := m.SampleCommand(r, false)
				if c, matched := m.Match(text + " " + after); ok && matched && len(c.Commands) == 2 {
					text, commands = text+" "+after, 2
				}
			}
			if c, ok := m.Match(text); !ok || len(c.Commands) != commands {
				return fmt.Errorf("freewords script: %q is not %d commands", text, commands)
			}
			cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
		}
	}
	out, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "freewords-script.json"), append(out, '\n'), 0o644)
}
