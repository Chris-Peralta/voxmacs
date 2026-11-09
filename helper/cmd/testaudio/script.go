package main

import (
	"encoding/json"
	"math/rand"
	"os"
	"path/filepath"

	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/testset"
)

const (
	scriptSize   = 300
	perCandidate = 8
	nopes        = 16
	drowses      = 16
)

func loadGrammar() (*grammar.File, error) {
	return grammar.Load(filepath.Join(*root, "grammar", "vocabulary.json"))
}

func writeScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	var cmds []testset.Command
	add := func(text, vocab string) {
		cmds = append(cmds, testset.Command{Text: text, Vocabulary: vocab})
	}
	for _, c := range g.Wake.Candidates {
		for i := 0; i < perCandidate; i++ {
			add(c, "asleep")
		}
	}
	for i := 0; i < nopes; i++ {
		add(g.Commands["undo"], "awake")
	}
	for i := 0; i < drowses; i++ {
		add(g.Commands["sleep"], "awake")
	}
	letters := g.Slots["letter"]
	colors := append([]string{""}, g.Slots["color"]...)
	actions := g.Slots["action"]
	order := r.Perm(len(letters))
	for i := 0; len(cmds) < scriptSize; i++ {
		text := actions[r.Intn(len(actions))]
		if c := colors[r.Intn(len(colors))]; c != "" {
			text += " " + c
		}
		add(text+" "+letters[order[i%len(letters)]], "awake")
		if i%len(letters) == len(letters)-1 {
			order = r.Perm(len(letters))
		}
	}
	r.Shuffle(len(cmds), func(i, j int) { cmds[i], cmds[j] = cmds[j], cmds[i] })
	for i := range cmds {
		cmds[i].ID = i + 1
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "commands-script.json"), append(data, '\n'), 0o644)
}

func readScript() (*testset.Script, error) {
	return testset.ReadScript(filepath.Join(*root, "testdata", "commands-script.json"))
}

// runScriptSize spoken Emacs command names, drawn from the snapshot that
// tools/emacs-commands.sh writes.
const runScriptSize = 120

func writeRunScript() error {
	names, err := testset.ReadLines(filepath.Join(*root, "testdata", "emacs-commands.txt"))
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	var cmds []testset.Command
	for i, k := range r.Perm(len(names))[:runScriptSize] {
		cmds = append(cmds, testset.Command{ID: i + 1, Text: "run " + names[k], Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "run-script.json"), append(data, '\n'), 0o644)
}

// writeMarksScript covers "this", "that", a scope alone and the actions
// pre, post and change. "scratch that" is in it because it sounds like
// "chuck that".
func writeMarksScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	var cmds []testset.Command
	add := func(text, vocab string, times int) {
		for i := 0; i < times; i++ {
			cmds = append(cmds, testset.Command{Text: text, Vocabulary: vocab})
		}
	}
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	for _, a := range g.Slots["action"] {
		for _, m := range g.Slots["mark"] {
			add(a+" "+m, "awake", 4)
		}
		for _, s := range g.Slots["scope"] {
			add(a+" "+s, "code", 1)
		}
		add(a+" "+pick(g.Slots["scope"])+" "+pick(g.Slots["mark"]), "code", 2)
	}
	for _, a := range []string{"pre", "post", "change"} {
		for i := 0; i < 12; i++ {
			text := a
			if c := pick(append([]string{""}, g.Slots["color"]...)); c != "" {
				text += " " + c
			}
			add(text+" "+pick(g.Slots["letter"]), "awake", 1)
		}
	}
	add(g.Commands["undo"], "awake", 12)
	r.Shuffle(len(cmds), func(i, j int) { cmds[i], cmds[j] = cmds[j], cmds[i] })
	for i := range cmds {
		cmds[i].ID = i + 1
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "marks-script.json"), append(data, '\n'), 0o644)
}
