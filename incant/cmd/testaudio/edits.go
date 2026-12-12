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

const editsPerPhrase = 8

// editsActions are the actions added with the clipboard and line edits,
// edits2Actions those added with wrapping, formatting and cursors,
// edits3Actions the view and language server actions.
var (
	editsActions  = []string{"copy", "carve", "comment", "indent", "dedent", "join", "break", "drop", "float", "puff", "clone up", "give"}
	edits2Actions = []string{"increment", "decrement", "arrange", "shuffle", "reverse", "extend", "extend front", "extend post"}
	edits3Actions = []string{"crown", "center", "bottom", "collapse", "unfold", "flash", "highlight", "follow", "scout", "scout all",
		"define", "reference", "hover", "type deaf", "relabel", "quick fix", "extract"}
)

// writeEditsScript covers, in edits-script, the clipboard and
// line-editing actions, paste, drag and "redo that"; in edits2-script
// wrap, repack, call, format, increment, arrange and extend; in
// edits3-script the view and language server actions and scroll.
func writeEditsScript(name string) error {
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
	phrases := func() []string {
		var out []string
		if name == "edits-script" {
			for _, a := range editsActions {
				out = append(out, a+" "+target())
			}
			return append(out, "paste "+pick(g.Slots["position"])+" "+target(),
				"drag up", "drag down", "drag up "+target(), "drag down "+target(), "redo that")
		}
		if name == "edits3-script" {
			for _, a := range edits3Actions {
				out = append(out, a+" "+target())
			}
			small := func() string { return spokenNumber(g, 1+r.Intn(9)) }
			return append(out, "scroll up", "scroll down", "scroll up "+small(), "scroll down "+small())
		}
		for _, a := range edits2Actions {
			out = append(out, a+" "+target())
		}
		pair := pick(g.Slots["pair"])
		return append(out, pair+" wrap "+target(), pick(g.Slots["pair"])+" repack "+target(),
			"void wrap "+target(), "void repack "+target(), "call "+target(), "call "+target()+" on "+target(),
			"format "+pick(g.Slots["formatter"])+" at "+target(), "format "+pick(g.Slots["reformatter"])+" at "+target())
	}
	for range editsPerPhrase {
		for _, c := range phrases() {
			if err := add(c); err != nil {
				return err
			}
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", name+".json"), append(data, '\n'), 0o644)
}
