package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"

	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/testset"
)

const editsPerPhrase = 8

// editsActions are the actions added with the clipboard and line edits.
var editsActions = []string{"copy", "carve", "comment", "indent", "dedent", "join", "break", "drop", "float", "puff", "clone up", "give"}

// writeEditsScript covers the clipboard and line-editing actions, paste,
// drag and "redo that", written to testdata/edits-script.json.
func writeEditsScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	parser, err := grammar.NewParser(g, "awake", g.Wake.Phrase)
	if err != nil {
		return err
	}
	var cmds []testset.Command
	add := func(text string) error {
		if _, ok := parser.Parse(text); !ok {
			return fmt.Errorf("edits script: %q is not a command", text)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
		return nil
	}
	target := func() string {
		hat := pick(g.Slots["letter"])
		if r.Intn(2) == 0 {
			hat = pick(g.Slots["color"]) + " " + hat
		}
		switch r.Intn(4) {
		case 0:
			return "this"
		case 1:
			return pick(g.Slots["scope"]) + " " + hat
		default:
			return hat
		}
	}
	for range editsPerPhrase {
		for _, a := range editsActions {
			if err := add(a + " " + target()); err != nil {
				return err
			}
		}
		for _, c := range []string{
			"paste " + pick(g.Slots["position"]) + " " + target(),
			"drag up", "drag down", "drag up " + target(), "drag down " + target(), "redo that",
		} {
			if err := add(c); err != nil {
				return err
			}
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "edits-script.json"), append(data, '\n'), 0o644)
}
