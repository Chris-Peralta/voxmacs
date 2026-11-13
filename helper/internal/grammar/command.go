package grammar

import (
	"slices"
	"strconv"
	"strings"
)

// Target is what an action acts on: a hat (color, shape and grapheme, a
// letter, digit or symbol word, in Letter) or a mark, in Window when
// numbered ("this split two"),
// changed by Modifiers, which apply from the last (nearest the mark) to
// the first. A line mark ("row", "long row", "up", "down") has a Number;
// a literal ("car dot", "number five") has only its Literal text.
// A range ("air past bomb") runs from the target to End, as Range says.
// A list ("air and bomb") has only Items.
type Target struct {
	Items     []Target   `json:"items,omitempty"`
	Modifiers []Modifier `json:"modifiers,omitempty"`
	Color     string     `json:"color,omitempty"`
	Shape     string     `json:"shape,omitempty"`
	Letter    string     `json:"letter,omitempty"`
	Mark      string     `json:"mark,omitempty"`
	Window    int        `json:"window,omitempty"`
	Number    *int       `json:"number,omitempty"`
	Literal   string     `json:"literal,omitempty"`
	Range     string     `json:"range,omitempty"`
	End       *Target    `json:"end,omitempty"`
}

// Modifier is one step of a target's chain. Type is "containing",
// "every", "grand", "ordinal", "relative" or "count" for a scope;
// otherwise it is the spoken modifier, such as "inside" or "start of".
// Index counts ordinals from 1, and from the end when negative ("last"
// is -1). Offset counts relative scopes, negative for "previous". Count
// is how many scopes a spoken number takes, from the ordinal, after the
// relative offset, or from the target's own ("three lines"), negative
// for "backward". Every makes them separate targets. Char is the
// grapheme of a glyph scope ("glyph dollar") or of the delimiter of
// "inside" and "outside" ("inside car pipe").
type Modifier struct {
	Type   string `json:"type"`
	Scope  string `json:"scope,omitempty"`
	Index  int    `json:"index,omitempty"`
	Offset int    `json:"offset,omitempty"`
	Count  int    `json:"count,omitempty"`
	Every  bool   `json:"every,omitempty"`
	Char   string `json:"char,omitempty"`
}

// Command is the semantic reading of a matched phrase, shared with the
// Elisp parser. An action's first target is inline; a second one, as in
// "bring air after bomb", is the Destination. Keys are key presses, each
// its modifier words and then its key word. A motion ("go left three
// words") has a Name, the direction, a Count and a Unit. "wrap" and
// "repack" name their delimiter in Name ("void" for spaces), and
// "format" its formatter in Formatter.
type Command struct {
	Command string `json:"command,omitempty"`
	Action  string `json:"action,omitempty"`
	Target
	Position    string     `json:"position,omitempty"`
	Destination *Target    `json:"destination,omitempty"`
	Name        string     `json:"name,omitempty"`
	Formatter   string     `json:"formatter,omitempty"`
	Text        string     `json:"text,omitempty"`
	Language    string     `json:"language,omitempty"`
	Count       int        `json:"count,omitempty"`
	Keys        [][]string `json:"keys,omitempty"`
	Unit        string     `json:"unit,omitempty"`
}

// Parser reads a phrase in one vocabulary into a Command.
type Parser struct {
	file    *File
	matcher *Matcher
	wake    string
}

func NewParser(f *File, vocabulary, wake string) (*Parser, error) {
	m, err := NewMatcher(f.Vocabulary(vocabulary, wake))
	if err != nil {
		return nil, err
	}
	return &Parser{file: f, matcher: m, wake: Normalize(wake)}, nil
}

func (p *Parser) Matcher() *Matcher { return p.matcher }

func (p *Parser) Parse(text string) (Command, bool) {
	m, ok := p.matcher.Match(text)
	if !ok {
		return Command{}, false
	}
	if drop := p.file.Commands["drop"]; m.Text == drop || strings.HasSuffix(m.Text, " "+drop) {
		return Command{Command: "drop"}, true
	}
	if m.Slots[FreeSlot] == m.Text {
		return Command{Command: "prose", Text: m.Text}, true
	}
	if c, ok := p.dictationCommand(m); ok {
		return c, true
	}
	if c, ok := p.windowCommand(m); ok {
		return c, true
	}
	if c, ok := p.numberCommand(m); ok {
		return c, true
	}
	if c, ok := p.keyCommand(m); ok {
		return c, true
	}
	for _, slot := range p.file.Actions.Slots {
		if action, ok := m.Slots[slot]; ok {
			return p.actionCommand(action, m.Bindings), true
		}
	}
	if text, ok := m.Slots[FreeSlot]; ok {
		if m.Slots["formatter"] == "" {
			return Command{Command: "prose", Text: text}, true
		}
		return Command{Command: "dictate", Formatter: m.Slots["formatter"], Text: text}, true
	}
	if language, ok := m.Slots["language"]; ok {
		return Command{Command: "force", Language: language}, true
	}
	if name, ok := m.Slots["emacs"]; ok {
		return Command{Command: "run", Name: name}, true
	}
	if m.Text == p.wake {
		return Command{Command: "wake"}, true
	}
	for name, word := range p.file.Commands {
		if m.Text == word {
			return Command{Command: name}, true
		}
	}
	return Command{}, false
}

func (p *Parser) actionCommand(action string, bs []Binding) Command {
	cmd := Command{Action: action}
	var targets []Target
	for _, b := range bs {
		switch b.Name {
		case "target":
			targets = append(targets, p.list(b.Sub))
		case "span":
			targets = append(targets, p.span(b.Sub))
		}
		switch p.file.Actions.Fields[b.Name] {
		case "position":
			cmd.Position = b.Value
		case "name":
			cmd.Name = b.Value
		case "formatter":
			cmd.Formatter = b.Value
		}
	}
	// "drag up" alone drags the line at the cursor.
	if len(targets) == 0 {
		targets = []Target{{Mark: "this"}}
	}
	cmd.Target = targets[0]
	if len(targets) > 1 {
		cmd.Destination = &targets[1]
	}
	return cmd
}

// list reads a target rule's bindings: one span, or several joined by
// "and".
func (p *Parser) list(bs []Binding) Target {
	var items []Target
	for _, b := range bs {
		if b.Name == "span" {
			items = append(items, p.span(b.Sub))
		}
	}
	if len(items) == 1 {
		return items[0]
	}
	return Target{Items: items}
}

// span reads one primitive, or two around a range word, the first
// defaulting to "this".
func (p *Parser) span(bs []Binding) Target {
	var ends []Target
	rangeWord := ""
	for i, b := range bs {
		switch b.Name {
		case "primitive":
			ends = append(ends, p.primitive(b.Sub))
		case "line":
			ends = append(ends, p.primitive(bs[:i+1]))
		case "number":
			n := p.number(b)
			ends = append(ends, Target{Mark: ends[0].Mark, Number: &n})
		case "range":
			rangeWord = b.Value
			if len(ends) == 0 {
				ends = append(ends, Target{Mark: "this"})
			}
		}
	}
	t := ends[0]
	if rangeWord != "" {
		t.Range, t.End = rangeWord, &ends[1]
	}
	return t
}

func (p *Parser) primitive(bs []Binding) Target {
	var t Target
	literal := false
	for _, b := range bs {
		switch b.Name {
		case "car", "numb":
			literal = true
		case "number":
			t.Literal = p.digits(b)
		case "chain":
			for _, m := range b.Sub {
				t.Modifiers = append(t.Modifiers, p.modifier(m.Sub))
			}
		case "color":
			t.Color = b.Value
		case "shape":
			t.Shape = b.Value
		case "small":
			t.Window = p.number(b)
		case "grapheme":
			if literal {
				t.Literal = p.char(b.Sub[0].Value)
			} else {
				t.Letter = b.Sub[0].Value
			}
		case "mark":
			t.Mark = b.Value
		case "line":
			t.Mark = b.Sub[0].Value
			n := p.number(b.Sub[1])
			t.Number = &n
		}
	}
	switch {
	case t.Letter != "" && t.Color == "":
		t.Color = "default"
	case t.Letter == "" && t.Mark == "" && t.Literal == "":
		t.Mark = "this"
	}
	return t
}

// modifier reads a mod rule's bindings.
func (p *Parser) modifier(bs []Binding) Modifier {
	m := Modifier{Type: "containing"}
	ordinal, offset, count := 0, 0, 0
	last, every, counted, backward := false, false, false, false
	for _, b := range bs {
		switch b.Name {
		case "modifier":
			return Modifier{Type: b.Value}
		case "side":
			m.Type = b.Value
		case "grapheme":
			return Modifier{Type: m.Type, Char: b.Sub[0].Value}
		case "kind":
			if g := b.Sub[0]; g.Name == "grapheme" {
				m.Scope, m.Char = "glyph", g.Sub[0].Value
			} else {
				m.Scope = g.Value
			}
		case "pkind":
			m.Scope = p.file.Plurals[b.Sub[0].Value]
		case "every":
			every = true
		case "grand":
			m.Type = "grand"
		case "ordinal":
			ordinal = p.file.Ordinals[b.Value]
		case "last":
			last = true
		case "relative":
			offset = 1
			if b.Value == "previous" {
				offset = -1
			}
		case "small":
			count, counted = p.number(b), true
		case "direction":
			backward = b.Value == "backward"
			if !counted {
				count, counted = 1, true
			}
		}
	}
	switch {
	case offset != 0:
		m.Type, m.Offset, m.Count = "relative", offset*max(ordinal, 1), count
	case last && counted:
		m.Type, m.Index, m.Count = "ordinal", -count, count
	case last:
		m.Type, m.Index = "ordinal", -max(ordinal, 1)
	case ordinal != 0:
		m.Type, m.Index, m.Count = "ordinal", ordinal, count
	case counted:
		m.Type, m.Count = "count", count
		if backward {
			m.Count = -count
		}
	case every:
		m.Type = "every"
	}
	m.Every = every && counted
	return m
}

// digits reads a small or number rule's bindings as the digits spoken:
// "twenty three" is "23", "one two" is "12", "one hundred five" "105".
func (p *Parser) digits(b Binding) string {
	if b.Name == "small" {
		n := 0
		for _, w := range b.Sub {
			n += p.file.Numbers[w.Value]
		}
		return strconv.Itoa(n)
	}
	if b.Sub[0].Name == "unit" {
		n := 100 * p.file.Numbers[b.Sub[0].Value]
		if len(b.Sub) > 1 {
			v, _ := strconv.Atoi(p.digits(b.Sub[1]))
			n += v
		}
		return strconv.Itoa(n)
	}
	var out strings.Builder
	for _, s := range b.Sub {
		out.WriteString(p.digits(s))
	}
	return out.String()
}

func (p *Parser) number(b Binding) int {
	n, _ := strconv.Atoi(p.digits(b))
	return n
}

// numberCommand reads "number <number>" and the repeat commands. Count is
// how many more times the last command runs: "three times" runs it twice
// more, "repeat that three times" three times more.
func (p *Parser) numberCommand(m Match) (Command, bool) {
	var num *Binding
	for i := range m.Bindings {
		if n := m.Bindings[i].Name; n == "small" || n == "number" {
			num = &m.Bindings[i]
		}
	}
	text := strings.TrimSuffix(m.Text, " "+p.file.Commands["drop"])
	switch {
	case strings.HasPrefix(text, "number "):
		return Command{Command: "type", Text: p.digits(*num)}, true
	case text == "twice" || text == "again":
		return Command{Command: "repeat", Count: 1}, true
	case strings.HasPrefix(text, "repeat that"):
		if num == nil {
			return Command{Command: "repeat", Count: 1}, true
		}
		return Command{Command: "repeat", Count: p.number(*num)}, true
	case num != nil && strings.HasSuffix(text, " times"):
		return Command{Command: "repeat", Count: p.number(*num) - 1}, true
	}
	return Command{}, false
}

// units are what a motion counts, by its spoken word.
var units = map[string]string{"line": "line", "lines": "line", "word": "word", "words": "word", "character": "char", "characters": "char"}

// dictationCommand reads the mode switches and dictation mode's commands.
func (p *Parser) dictationCommand(m Match) (Command, bool) {
	text := strings.TrimSuffix(m.Text, " "+p.file.Commands["drop"])
	for name, phrase := range p.file.Modes {
		if text == phrase {
			return Command{Command: "mode", Name: name}, true
		}
	}
	words := strings.Fields(text)
	has := func(name string) bool {
		return slices.ContainsFunc(m.Bindings, func(b Binding) bool { return b.Name == name })
	}
	switch {
	case slices.Contains([]string{"capital", "no cap", "no space"}, text):
		return Command{Command: "next", Name: strings.Replace(text, "capital", "cap", 1)}, true
	case slices.Contains([]string{"capital that", "no cap that", "no space that"}, text):
		return Command{Command: "reformat", Name: strings.Replace(strings.TrimSuffix(text, " that"), "capital", "cap", 1)}, true
	case text == "go line start" || text == "go line end":
		return Command{Command: "go", Name: strings.TrimPrefix(text, "go ")}, true
	case has("vertical") || has("horizontal"):
		c := Command{Command: words[0], Name: words[1], Unit: units[words[len(words)-1]]}
		if c.Command == "clear" {
			c.Command = "delete"
		}
		for _, b := range m.Bindings {
			if b.Name == "small" {
				c.Count = p.number(b)
			}
		}
		return c, true
	case strings.HasPrefix(text, "spell that "):
		var letters strings.Builder
		for _, b := range m.Bindings {
			if b.Name == "letters" {
				for _, l := range b.Sub {
					letters.WriteString(p.file.Letters[l.Value])
				}
			}
		}
		return Command{Command: "spell", Formatter: m.Slots["formatter"], Text: letters.String()}, true
	case strings.HasPrefix(text, "format selection "):
		return Command{Command: "format", Formatter: m.Slots["formatter"]}, true
	case strings.HasPrefix(text, "recent "):
		c := Command{Command: "recent", Name: words[1]}
		if len(m.Bindings) > 0 {
			c.Count = p.number(m.Bindings[0])
		}
		return c, true
	case strings.HasPrefix(text, "copy to vocabulary"):
		return Command{Command: "vocab", Text: m.Slots[FreeSlot]}, true
	case strings.HasPrefix(text, "copy to replacements as "):
		return Command{Command: "replace", Text: m.Slots[FreeSlot]}, true
	}
	return Command{}, false
}

// windowCommand reads "split <direction>", "go split <n>" and "tab
// <direction>". Count is how many lines "split grow" and "split shrink"
// take, or which window "go split" selects.
func (p *Parser) windowCommand(m Match) (Command, bool) {
	words := strings.Fields(strings.TrimSuffix(m.Text, " "+p.file.Commands["drop"]))
	if len(words) < 2 {
		return Command{}, false
	}
	var c Command
	switch {
	case words[0] == "split" || words[0] == "tab":
		c = Command{Command: words[0], Name: words[1]}
	case words[0] == "go" && words[1] == "split":
		c = Command{Command: "split", Name: "go"}
	default:
		return Command{}, false
	}
	for _, b := range m.Bindings {
		if b.Name == "small" {
			c.Count = p.number(b)
		}
	}
	return c, true
}

// keyCommand reads key presses, spelling, typed symbols and paired
// symbols.
func (p *Parser) keyCommand(m Match) (Command, bool) {
	text := strings.TrimSuffix(m.Text, " "+p.file.Commands["drop"])
	if strings.HasPrefix(text, "macro ") {
		c := Command{Command: "macro", Name: strings.Fields(text)[1]}
		if v, ok := m.Slots[FreeSlot]; ok {
			c.Text = v
		} else if v, ok := m.Slots["macro"]; ok {
			c.Text = v
		}
		return c, true
	}
	if len(m.Bindings) == 0 {
		return Command{}, false
	}
	b := m.Bindings[0]
	switch {
	case b.Name == "abbreviation":
		return Command{Command: "brief", Name: b.Value}, true
	case strings.HasPrefix(text, "spell ") || strings.HasPrefix(text, "ship "):
		var out strings.Builder
		for _, l := range b.Sub {
			out.WriteString(p.file.Letters[l.Value])
		}
		if strings.HasPrefix(text, "ship ") {
			return Command{Command: "type", Text: strings.ToUpper(out.String())}, true
		}
		return Command{Command: "type", Text: out.String()}, true
	case b.Name == "typed":
		return Command{Command: "type", Text: p.file.Typed[b.Value]}, true
	case b.Name == "pair" && len(m.Bindings) == 1:
		return Command{Command: "pair", Name: b.Value}, true
	case b.Name == "keys":
		var keys [][]string
		for _, k := range b.Sub {
			keys = append(keys, keyWords(k.Sub))
		}
		return Command{Command: "key", Keys: keys}, true
	case b.Name == "mods":
		return Command{Command: "key", Keys: [][]string{keyWords(m.Bindings)}}, true
	case slices.Contains([]string{"letter", "symbol", "arrow", "specialkey", "fkey"}, b.Name):
		return Command{Command: "key", Keys: [][]string{{b.Value}}}, true
	}
	return Command{}, false
}

// char is the character a grapheme word names.
func (p *Parser) char(word string) string {
	if c, ok := p.file.Letters[word]; ok {
		return c
	}
	if c, ok := p.file.Symbols[word]; ok {
		return c
	}
	return strconv.Itoa(p.file.Numbers[word])
}

// keyWords flattens a key's modifier and key bindings into words.
func keyWords(bs []Binding) []string {
	var out []string
	for _, b := range bs {
		if b.Sub != nil {
			out = append(out, keyWords(b.Sub)...)
		} else {
			out = append(out, b.Value)
		}
	}
	return out
}
