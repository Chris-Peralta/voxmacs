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

const edits4PerPhrase = 6

// edits4Rows are said alone and edits4Counted with or without a count;
// the rest follow a lookup command.
var (
	edits4Rows      = []string{"mark", "go back", "global go back"}
	edits4Counted   = []string{"term left", "term right", "term up", "term down", "term kill", "transpose char", "transpose word", "transpose line", "transpose term", "transpose sentence"}
	edits4Variables = []string{"fill column", "tab width", "load path", "case fold search", "indent tabs mode", "kill ring"}
	edits4Apropos   = []string{"window", "buffer", "face", "region", "search", "mark ring"}
	edits4Manuals   = []string{"emacs", "elisp", "org", "calc", "eshell", "eglot"}
)

// writeEdits4Script covers the mark ring, sexp motion, transpose and the
// lookups, with "take mark" beside "mark".
func writeEdits4Script() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	names, err := testset.ReadLines(filepath.Join(*commands, "testdata", "emacs-commands.txt"))
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	parser, err := meanings.NewParser(g, base.Default(), "awake")
	if err != nil {
		return err
	}
	var phrases []string
	for range edits4PerPhrase {
		phrases = append(phrases, edits4Rows...)
		phrases = append(phrases, "take mark", "describe function "+pick(names), "describe variable "+pick(edits4Variables),
			"apropos "+pick(edits4Apropos), "manual "+pick(edits4Manuals))
		for _, c := range edits4Counted {
			if r.Intn(2) == 0 {
				c += " " + spokenNumber(g, 2+r.Intn(4))
			}
			phrases = append(phrases, c)
		}
	}
	r.Shuffle(len(phrases), func(i, j int) { phrases[i], phrases[j] = phrases[j], phrases[i] })
	var cmds []testset.Command
	for _, p := range phrases {
		if _, ok := parser.Parse(p); !ok {
			return fmt.Errorf("edits4 script: %q is not a command", p)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "edits4-script.json"), append(data, '\n'), 0o644)
}
