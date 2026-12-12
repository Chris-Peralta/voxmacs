package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"
	"strings"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/meanings"
	"voxmacs/helper/internal/testset"
)

const modesPerPhrase = 3

// prose is what dictation and mixed modes are measured on: plain
// sentences, spoken punctuation, and sentences that hold command words.
var prose = []string{
	"the meeting moved to friday afternoon",
	"please review this change before lunch",
	"we should fix the parser first",
	"thanks for the quick reply",
	"let me know when you are ready",
	"i think the cache is stale",
	"remember to update the documentation",
	"the tests pass on my machine",
	"we can ship it next week",
	"open the file and read every line",
	"hello comma how are you question mark",
	"the build failed again period",
	"first comma second comma and third period",
	"that was close exclamation mark",
	"dear team colon",
	"see you tomorrow period new paragraph",
	"we should take this approach",
	"go ahead and merge it",
	"say that again please",
	"bring the laptop to the meeting",
	"the command line tool works",
	"clear the cache before you start",
	"select the best option",
	"press the button twice",
	"copy the files to the server",
	"the first line is wrong",
	"change the color to blue",
	"move the box after lunch",
	"this mode is better",
	"we need more time",
}

// writeModesScript covers dictation mode's commands, prose typed in
// dictation and mixed mode, and commands in mixed mode, written to
// testdata/modes-script.json.
func writeModesScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	parsers := map[string]*meanings.Parser{}
	for _, v := range []string{"dictation", "mixed"} {
		if parsers[v], err = meanings.NewParser(g, base.Default(), v); err != nil {
			return err
		}
	}
	small := func() string { return spokenNumber(g, 1+r.Intn(r.Intn(20)+1)) }
	letters := func() string {
		var ls []string
		for range 2 + r.Intn(3) {
			ls = append(ls, pick(g.Slots["letter"]))
		}
		return strings.Join(ls, " ")
	}
	words := func() string {
		w := strings.Fields(pick(prose))
		n := 1 + r.Intn(3)
		return strings.Join(w[:min(n, len(w))], " ")
	}
	var cmds []testset.Command
	add := func(text, vocab string) error {
		if _, ok := parsers[vocab].Parse(text); !ok {
			return fmt.Errorf("modes script: %q is not a %s command", text, vocab)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: vocab})
		return nil
	}
	fixed := []string{
		"command mode", "mixed mode", "dictation mode", "sleep now", "scratch that",
		"capital", "no cap", "no space", "capital that", "no cap that", "no space that",
		"go line start", "go line end", "scratch selection", "select that", "recent list", "copy to vocabulary",
	}
	built := []func() string{
		func() string { return "press " + pick(g.Slots["modkey"]) + " " + pick(g.Slots["letter"]) },
		func() string {
			return "go " + pick([]string{"up", "down"}) + " " + small() + " " + pick([]string{"line", "lines"})
		},
		func() string {
			return "go " + pick([]string{"left", "right"}) + " " + small() + " " + pick([]string{"words", "characters"})
		},
		func() string {
			return pick([]string{"select", "clear"}) + " " + pick([]string{"left", "right"}) + " " + small() + " " + pick([]string{"word", "words", "characters"})
		},
		func() string {
			if r.Intn(2) == 0 {
				return "spell that " + letters()
			}
			return "spell that " + pick(g.Slots["formatter"]) + " " + letters()
		},
		func() string { return "format selection " + pick(g.Slots["formatter"]) },
		func() string { return "recent " + pick([]string{"repeat", "copy"}) + " " + small() },
		func() string { return pick([]string{"copy to vocabulary as ", "copy to replacements as "}) + words() },
		func() string { return "formatted " + pick(g.Slots["formatter"]) + " " + words() },
		func() string { return "escape " + pick([]string{"command mode", "scratch that", "capital", words()}) },
	}
	for range modesPerPhrase {
		for _, f := range fixed {
			if err := add(f, "dictation"); err != nil {
				return err
			}
		}
		for _, b := range built {
			if err := add(b(), "dictation"); err != nil {
				return err
			}
		}
	}
	for _, p := range prose {
		if err := add(p, "dictation"); err != nil {
			return err
		}
	}
	// Mixed mode: the mode phrases, commands from the main script, and
	// half the prose.
	main, err := testset.ReadScript(filepath.Join(*commands, "testdata", "commands-script.json"))
	if err != nil {
		return err
	}
	for range modesPerPhrase {
		for _, f := range []string{"command mode", "dictation mode"} {
			if err := add(f, "mixed"); err != nil {
				return err
			}
		}
	}
	var awake []string
	for _, c := range main.Commands {
		if c.Vocabulary == "awake" {
			awake = append(awake, c.Text)
		}
	}
	for range 40 {
		if err := add(pick(awake), "mixed"); err != nil {
			return err
		}
	}
	for _, p := range prose[:len(prose)/2] {
		if err := add(p, "mixed"); err != nil {
			return err
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "modes-script.json"), append(data, '\n'), 0o644)
}
