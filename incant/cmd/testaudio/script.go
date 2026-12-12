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
	"voxmacs/helper/internal/meanings"
	"voxmacs/helper/internal/testset"
)

const (
	scriptSize   = 300
	perCandidate = 8
	nopes        = 16
	drowses      = 16
)

func loadGrammar() (*grammar.File, error) {
	return grammar.Load(filepath.Join(*commands, "grammar", "vocabulary.json"))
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
		add("scratch that", "awake")
	}
	for i := 0; i < drowses; i++ {
		add("sleep now", "awake")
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
	return os.WriteFile(filepath.Join(*commands, "testdata", "commands-script.json"), append(data, '\n'), 0o644)
}

func readScript() (*testset.Script, error) {
	return testset.ReadScript(filepath.Join(*commands, "testdata", "commands-script.json"))
}

// runScriptSize spoken Emacs command names, drawn from the snapshot that
// tools/emacs-commands.sh writes.
const runScriptSize = 120

func writeRunScript() error {
	names, err := testset.ReadLines(filepath.Join(*commands, "testdata", "emacs-commands.txt"))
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
	return os.WriteFile(filepath.Join(*commands, "testdata", "run-script.json"), append(data, '\n'), 0o644)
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
	add("scratch that", "awake", 12)
	r.Shuffle(len(cmds), func(i, j int) { cmds[i], cmds[j] = cmds[j], cmds[i] })
	for i := range cmds {
		cmds[i].ID = i + 1
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "marks-script.json"), append(data, '\n'), 0o644)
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
	return os.WriteFile(filepath.Join(*commands, "testdata", "dictate-script.json"), append(data, '\n'), 0o644)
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
	return os.WriteFile(filepath.Join(*commands, "testdata", "transfer-script.json"), append(data, '\n'), 0o644)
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
	parsers := map[string]*meanings.Parser{}
	for _, v := range []string{"awake", "code"} {
		if parsers[v], err = meanings.NewParser(g, base.Default(), v); err != nil {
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
	return os.WriteFile(filepath.Join(*commands, "testdata", "lists-script.json"), append(data, '\n'), 0o644)
}

// scopesWords are the words scopes-script covers, each in at least
// scopesPerWord commands.
var scopesWords = []string{
	"inside", "bounds", "leading", "trailing", "just", "visible", "start of", "end of",
	"until", "between", "first", "second", "third", "fourth", "fifth", "last", "next", "previous", "grand",
	"char", "sub", "token", "sentence", "file", "link", "paint", "string",
	"pair", "round", "box", "curly", "diamond", "quad", "twin", "skis",
	"class", "call", "comment", "lambda", "list", "map", "item", "key", "value", "name", "type", "condition",
}

const scopesPerWord = 4

// scopes2Words are the second round of scope and modifier words, in
// their own set so that scopes-tts stays as measured.
var scopes2Words = []string{
	"content", "empty", "its", "slice", "full line", "short block", "short paint", "instance",
	"funk name", "class name", "params", "identifier", "invoke", "branch", "if state", "regex",
}

const scopes2PerWord = 6

// scopes3Words are the markup scopes, escaped delimiters, cursorfree's
// extra forms, "place" and forcing a language; each language word is
// covered on its own.
var scopes3Words = []string{
	"escaped round", "escaped box", "escaped quad", "escaped twin",
	"section", "sub section", "sub sub section", "part", "chapter", "paragraph", "sub paragraph",
	"environment", "command", "element", "tags", "start tag", "end tag", "code cell",
	"left paint", "right paint", "trim", "unit", "selector", "attribute", "place", "clear language mode",
}

const scopes3PerWord = 6

// writeScopesScript covers modifier chains, scopes, ordinals, relative
// scopes and range words: perWord commands for each of words, written
// to testdata/<name>.json.
func writeScopesScript(name string, words []string, perWord int) error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	isCode := func(w string) bool { return slices.Contains(g.Slots["codescope"], w) }
	scopeWord := func(code bool) string {
		if code && r.Intn(2) == 0 {
			return pick(g.Slots["codescope"])
		}
		return pick(g.Slots["scope"])
	}
	scoped := func(scope string) string {
		switch r.Intn(6) {
		case 0:
			return "every " + scope
		case 1:
			return pick(g.Slots["ordinal"]) + " " + scope
		case 2:
			return pick(g.Slots["relative"]) + " " + scope
		}
		return scope
	}
	mark := func(chained bool) string {
		switch r.Intn(3) {
		case 0:
			if chained {
				return ""
			}
		case 1:
			return pick(g.Slots["mark"])
		}
		if c := pick(append([]string{"", ""}, g.Slots["color"]...)); c != "" {
			return c + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["letter"])
	}
	target := func(focus string, code bool) string {
		var mod string
		switch {
		case slices.Contains(g.Slots["modifier"], focus):
			mod = focus
			if r.Intn(2) == 0 {
				mod += " " + scoped(scopeWord(code))
			}
		case slices.Contains(g.Slots["ordinal"], focus):
			mod = focus + " " + pick([]string{"", "last ", "next ", "previous "}) + scopeWord(code)
		case focus == "last":
			mod = pick(append([]string{""}, g.Slots["ordinal"]...))
			mod = strings.TrimSpace(mod+" last") + " " + scopeWord(code)
		case focus == "next" || focus == "previous":
			mod = strings.TrimSpace(pick(append([]string{"", ""}, g.Slots["ordinal"]...))+" "+focus) + " " + scopeWord(code)
		case focus == "grand":
			mod = "grand " + scopeWord(code)
		default:
			mod = scoped(focus)
		}
		if r.Intn(4) == 0 {
			mod = pick(g.Slots["modifier"]) + " " + mod
		}
		return strings.TrimSpace(mod + " " + mark(true))
	}
	parsers := map[string]*meanings.Parser{}
	for _, v := range []string{"awake", "code"} {
		if parsers[v], err = meanings.NewParser(g, base.Default(), v); err != nil {
			return err
		}
	}
	if slices.Contains(words, "clear language mode") {
		words = append(slices.Clone(words), g.Slots["language"]...)
	}
	var cmds []testset.Command
	for k := 0; k < perWord; k++ {
		for _, w := range words {
			code := isCode(w) || r.Intn(3) == 0
			var text string
			switch {
			case w == "clear language mode":
				text = w
			case slices.Contains(g.Slots["language"], w):
				text = "force " + w
			case w == "place":
				text = "place " + target(scopeWord(code), code)
			case w == "its":
				text = pick(g.Slots["transfer"]) + " " + mark(false) + " " + pick(g.Slots["position"]) + " its " + scopeWord(code)
			case slices.Contains(g.Slots["range"], w), slices.Contains(g.Slots["slice"], w):
				text = pick(g.Slots["action"]) + " " + mark(false) + " " + w + " " + target(scopeWord(code), code)
			case r.Intn(5) == 0:
				text = pick(g.Slots["transfer"]) + " " + target(w, code) + " " + pick(g.Slots["position"]) + " " + mark(false)
			default:
				text = pick(g.Slots["action"]) + " " + target(w, code)
			}
			vocab := map[bool]string{false: "awake", true: "code"}[code]
			if _, ok := parsers[vocab].Parse(text); !ok {
				return fmt.Errorf("scopes script: %q is not a %s command", text, vocab)
			}
			cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: vocab})
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", name+".json"), append(data, '\n'), 0o644)
}

// spokenNumber says n (0 to 99) as the grammar's small rule does.
func spokenNumber(g *grammar.File, n int) string {
	byValue := map[int]string{}
	for w, v := range g.Numbers {
		byValue[v] = w
	}
	if n < 20 || n%10 == 0 {
		return byValue[n]
	}
	return byValue[n-n%10] + " " + byValue[n%10]
}

const countsPerWord = 3

// writeCountsScript covers counts with plural scopes, ordinals past
// fifth, line marks, numbers and repeating: countsPerWord commands for
// each new word, written to testdata/counts-script.json.
func writeCountsScript() error {
	g, err := loadGrammar()
	if err != nil {
		return err
	}
	r := rand.New(rand.NewSource(*seed))
	pick := func(s []string) string { return s[r.Intn(len(s))] }
	parsers := map[string]*meanings.Parser{}
	for _, v := range []string{"awake", "code"} {
		if parsers[v], err = meanings.NewParser(g, base.Default(), v); err != nil {
			return err
		}
	}
	codePlural := func(w string) bool { return slices.Contains(g.Slots["codeplural"], w) }
	mark := func() string {
		switch r.Intn(4) {
		case 0:
			return ""
		case 1:
			return " " + pick(g.Slots["mark"])
		}
		if c := pick(append([]string{"", ""}, g.Slots["color"]...)); c != "" {
			return " " + c + " " + pick(g.Slots["letter"])
		}
		return " " + pick(g.Slots["letter"])
	}
	small := func() string { return spokenNumber(g, 2+r.Intn(r.Intn(98)+1)) }
	plural := func(code bool) string {
		if code && r.Intn(2) == 0 {
			return pick(g.Slots["codeplural"])
		}
		return pick(g.Slots["plural"])
	}
	counted := func(p, n string) string {
		switch r.Intn(6) {
		case 0:
			return "first " + n + " " + p
		case 1:
			return "last " + n + " " + p
		case 2:
			return pick(g.Slots["relative"]) + " " + n + " " + p
		case 3:
			return n + " " + p + " " + pick(g.Slots["direction"])
		case 4:
			return "every " + n + " " + p
		}
		return n + " " + p
	}
	line := func(n string) string {
		w := pick(append(g.Slots["row"], g.Slots["longrow"]...))
		if r.Intn(4) == 0 {
			return w + " " + n + " " + pick(g.Slots["range"][:2]) + " " + small()
		}
		return w + " " + n
	}
	action := func(target string) string {
		if r.Intn(5) == 0 {
			dest := ""
			for dest == "" {
				dest = mark()
			}
			return pick(g.Slots["transfer"]) + " " + target + " " + pick(g.Slots["position"]) + dest
		}
		return pick(g.Slots["action"]) + " " + target
	}
	var focus []string
	focus = append(focus, g.Slots["plural"]...)
	focus = append(focus, g.Slots["codeplural"]...)
	focus = append(focus, g.Slots["ordinal"][5:]...)
	for _, s := range []string{"zero", "unit", "teen", "tens", "direction", "row", "longrow"} {
		focus = append(focus, g.Slots[s]...)
	}
	focus = append(focus, "hundred", "number", "times", "repeat that", "twice", "again")
	var cmds []testset.Command
	for k := 0; k < countsPerWord; k++ {
		for _, w := range focus {
			code := codePlural(w) || r.Intn(3) == 0
			var text string
			switch {
			case slices.Contains(g.Slots["plural"], w) || codePlural(w):
				text = action(counted(w, small()) + mark())
			case slices.Contains(g.Slots["ordinal"], w):
				text = action(w + " " + pick([]string{"", "last "}) + pick(g.Slots["scope"]) + mark())
			case slices.Contains(g.Slots["direction"], w):
				text = action(small() + " " + plural(code) + " " + w + mark())
			case slices.Contains(g.Slots["row"], w) || w == "long row":
				text = action(w + " " + small())
				if r.Intn(4) == 0 {
					text = action(w + " " + small() + " " + pick(g.Slots["range"][:2]) + " " + small())
				}
			case w == "hundred":
				text = "number " + pick(g.Slots["unit"]) + " hundred " + small()
			case w == "number":
				text = "number " + small()
			case w == "times":
				text = small() + " times"
			case w == "repeat that":
				text = w + pick([]string{"", " " + small() + " times"})
			case w == "twice" || w == "again":
				text = w
			default:
				n := w
				if slices.Contains(g.Slots["tens"], w) && r.Intn(2) == 0 {
					n += " " + pick(g.Slots["unit"])
				}
				switch r.Intn(3) {
				case 0:
					text = "number " + n
				case 1:
					text = action(line(n))
				default:
					text = action(counted(plural(code), n) + mark())
				}
			}
			vocab := map[bool]string{false: "awake", true: "code"}[code]
			if _, ok := parsers[vocab].Parse(text); !ok {
				return fmt.Errorf("counts script: %q is not a %s command", text, vocab)
			}
			cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: vocab})
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "counts-script.json"), append(data, '\n'), 0o644)
}

const keysPerWord = 3

// writeKeysScript covers graphemes, glyphs, keys, spelling, symbols,
// paired symbols, formatters, abbreviations, macros, marks and
// literals: keysPerWord commands for each new word, written to
// testdata/keys-script.json.
func writeKeysScript() error {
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
	graphemes := append(append(append(slices.Clone(g.Slots["letter"]), g.Slots["unit"]...), g.Slots["symbol"]...), "zero")
	hat := func(gr string) string {
		if c := pick(append([]string{"", ""}, g.Slots["color"]...)); c != "" {
			return c + " " + gr
		}
		return gr
	}
	target := func() string {
		switch r.Intn(3) {
		case 0:
			return pick(g.Slots["mark"][:2])
		case 1:
			return pick(g.Slots["scope"]) + " " + hat(pick(graphemes))
		}
		return hat(pick(graphemes))
	}
	action := func(t string) string {
		if r.Intn(4) == 0 {
			return pick(g.Slots["transfer"]) + " " + t + " " + pick(g.Slots["position"]) + " " + target()
		}
		return pick(g.Slots["action"]) + " " + t
	}
	key := func(k string) string {
		if r.Intn(3) == 0 {
			return pick(g.Slots["modkey"]) + " " + k
		}
		return k
	}
	text := func() string {
		words := []string{"hello", "world", "user", "name", "get", "value", "next", "item"}
		return strings.Join([]string{pick(words), pick(words)}[:1+r.Intn(2)], " ")
	}
	var focus []string
	for _, s := range []string{"symbol", "unit", "zero", "special", "modkey", "arrow", "specialkey", "fkey", "typed", "pair"} {
		focus = append(focus, g.Slots[s]...)
	}
	focus = append(focus, "glyph", "outside", "press", "spell", "ship", "brief", "macro record", "macro stop",
		"macro play", "macro save as", "source", "nothing", "clip", "primary", "car", "number")
	focus = append(focus, g.Slots["formatter"][slices.Index(g.Slots["formatter"], "all cap"):]...)
	var cmds []testset.Command
	for k := 0; k < keysPerWord; k++ {
		for _, w := range focus {
			var t string
			switch {
			case slices.Contains(g.Slots["symbol"], w) || slices.Contains(g.Slots["unit"], w) || w == "zero":
				switch r.Intn(3) {
				case 0:
					t = action(hat(w))
				case 1:
					t = key(w)
					if w == "zero" || slices.Contains(g.Slots["unit"], w) {
						t = pick(g.Slots["modkey"]) + " " + w
					}
				default:
					t = action(pick([]string{"glyph ", "inside car ", "outside car "}) + w)
				}
			case w == "special":
				t = action(hat(w))
			case slices.Contains(g.Slots["modkey"], w):
				t = w + " " + pick(append(slices.Clone(g.Slots["letter"]), g.Slots["symbol"]...))
			case slices.Contains(g.Slots["arrow"], w) || slices.Contains(g.Slots["specialkey"], w) || slices.Contains(g.Slots["fkey"], w):
				t = key(w)
				if r.Intn(4) == 0 {
					t = "press " + t
				}
			case slices.Contains(g.Slots["typed"], w) || slices.Contains(g.Slots["pair"], w):
				t = w
			case w == "glyph" || w == "outside":
				t = action(map[string]string{"glyph": "glyph ", "outside": "outside car "}[w] + pick(graphemes))
			case w == "press":
				t = "press " + key(pick(graphemes))
				if r.Intn(2) == 0 {
					t += " " + key(pick(append(slices.Clone(g.Slots["letter"]), g.Slots["specialkey"]...)))
				}
			case w == "spell" || w == "ship":
				t = w
				for n := 1 + r.Intn(5); n > 0; n-- {
					t += " " + pick(g.Slots["letter"])
				}
			case w == "brief":
				t = "brief " + pick(g.Slots["abbreviation"])
			case w == "macro save as":
				t = w + " " + text()
			case strings.HasPrefix(w, "macro"):
				t = w
			case slices.Contains(g.Slots["mark"], w):
				t = action(w)
				if w == "clip" || w == "primary" {
					t = pick([]string{"bring ", "move "}) + target() + " to " + w
					if r.Intn(2) == 0 {
						t = "bring " + w + " " + pick(g.Slots["position"]) + " " + target()
					}
				}
			case w == "car":
				t = pick([]string{"bring car ", "take car ", "chuck token car "}) + pick(graphemes)
			case w == "number":
				t = "bring number " + spokenNumber(g, r.Intn(100)) + " " + pick(g.Slots["position"]) + " " + target()
			default:
				t = w + " " + text()
			}
			if _, ok := parser.Parse(t); !ok {
				return fmt.Errorf("keys script: %q is not a command", t)
			}
			cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: t, Vocabulary: "awake"})
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "keys-script.json"), append(data, '\n'), 0o644)
}
