package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"
	"strings"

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
// front, post and change. "scratch that" is in it because it sounds like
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
	for _, a := range []string{"front", "post", "change"} {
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

// dictationPhrases are what "say" and the code formatters are measured on.
var dictationPhrases = []string{
	"say hello world",
	"say the meeting moved to friday afternoon",
	"say please review this change before lunch",
	"say we should fix the parser first",
	"say thanks for the quick reply",
	"say this function returns the user name",
	"say the build is failing again",
	"say let me know when you are ready",
	"say i think the cache is stale",
	"say remember to update the documentation",
	"sentence the tests pass on my machine",
	"sentence we can ship it next week",
	"sentence call the server and wait for an answer",
	"sentence open the file and read every line",
	"title the old man and the sea",
	"title getting started with emacs",
	"snake get user name",
	"snake max retry count",
	"snake parse config file",
	"snake is valid email",
	"camel fetch account details",
	"camel on button click",
	"camel total price",
	"pascal http request handler",
	"pascal user profile",
	"dash main menu item",
	"dash side bar width",
	"constant default timeout",
	"constant max buffer size",
	"snake read lines",
}

func writeDictationScript() error {
	var cmds []testset.Command
	for i, p := range dictationPhrases {
		cmds = append(cmds, testset.Command{ID: i + 1, Text: p, Vocabulary: "awake"})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "dictate-script.json"), append(data, '\n'), 0o644)
}

const transferScriptSize = 120

// writeTransferScript covers commands with a destination or a second
// target, and the single-target actions clone, drink and pour.
func writeTransferScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	target := func(code bool) string {
		var words []string
		if code && r.Intn(2) == 0 {
			words = append(words, pick(g.Slots["scope"]))
		}
		if r.Intn(5) == 0 {
			return joinWords(append(words, pick(g.Slots["mark"])))
		}
		if c := pick(append([]string{""}, g.Slots["color"]...)); c != "" {
			words = append(words, c)
		}
		return joinWords(append(words, pick(g.Slots["letter"])))
	}
	var cmds []testset.Command
	for len(cmds) < transferScriptSize {
		code := r.Intn(3) == 0
		var text string
		switch r.Intn(4) {
		case 0, 1:
			text = pick(g.Slots["transfer"]) + " " + target(code)
			if r.Intn(4) != 0 {
				text += " " + pick(g.Slots["position"]) + " " + target(code)
			}
		case 2:
			text = pick(g.Slots["exchange"]) + " " + target(code) + " with " + target(code)
		default:
			text = pick([]string{"clone", "drink", "pour"}) + " " + target(code)
		}
		vocab := "awake"
		if code {
			vocab = "code"
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: vocab})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "transfer-script.json"), append(data, '\n'), 0o644)
}

func joinWords(words []string) string { return strings.Join(words, " ") }

const listsScriptSize = 120

// writeListsScript covers ranges, head and tail, lists and "every".
func writeListsScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	primitive := func(code bool) string {
		var words []string
		if r.Intn(6) == 0 {
			words = append(words, pick(g.Slots["modifier"]))
		}
		if code && r.Intn(3) == 0 {
			words = append(words, pick(g.Slots["scope"]))
		}
		if r.Intn(6) == 0 {
			return joinWords(append(words, pick(g.Slots["mark"])))
		}
		if c := pick(append([]string{""}, g.Slots["color"]...)); c != "" {
			words = append(words, c)
		}
		return joinWords(append(words, pick(g.Slots["letter"])))
	}
	item := func(code bool) string {
		switch {
		case code && r.Intn(4) == 0:
			s := "every " + pick(g.Slots["scope"])
			if r.Intn(2) == 0 {
				s += " " + primitive(false)
			}
			return s
		case r.Intn(4) == 0:
			return primitive(code) + " past " + primitive(code)
		}
		return primitive(code)
	}
	list := func(code bool) string {
		items := []string{item(code)}
		for n := 1 + r.Intn(3); len(items) < n; {
			items = append(items, item(code))
		}
		return strings.Join(items, " and ")
	}
	parsers := map[string]*grammar.Parser{}
	for _, v := range []string{"awake", "code"} {
		if parsers[v], err = grammar.NewParser(g, v, g.Wake.Phrase); err != nil {
			return err
		}
	}
	var cmds []testset.Command
	for len(cmds) < listsScriptSize {
		code := r.Intn(2) == 0
		var text string
		switch r.Intn(6) {
		case 0:
			text = pick(g.Slots["action"]) + " past " + primitive(code)
		case 1:
			text = pick(g.Slots["action"]) + " " + pick(g.Slots["modifier"])
		case 2:
			dest := item(code)
			if r.Intn(4) == 0 {
				dest = list(code)
			}
			text = pick(g.Slots["transfer"]) + " " + list(code) + " " + pick(g.Slots["position"]) + " " + dest
		default:
			text = pick(g.Slots["action"]) + " " + list(code)
		}
		vocab := "awake"
		if code {
			vocab = "code"
		}
		if _, ok := parsers[vocab].Parse(text); !ok {
			return fmt.Errorf("lists script: %q is not a %s command", text, vocab)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: vocab})
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*root, "testdata", "lists-script.json"), append(data, '\n'), 0o644)
}
