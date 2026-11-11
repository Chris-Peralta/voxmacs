package grammar

// Target is what an action acts on: a hat (color and letter) or a mark,
// changed by Modifiers, which apply from the last (nearest the mark) to
// the first. A range ("air past bomb") runs from the target to End, as
// Range says. A list ("air and bomb") has only Items.
type Target struct {
	Items     []Target   `json:"items,omitempty"`
	Modifiers []Modifier `json:"modifiers,omitempty"`
	Color     string     `json:"color,omitempty"`
	Letter    string     `json:"letter,omitempty"`
	Mark      string     `json:"mark,omitempty"`
	Range     string     `json:"range,omitempty"`
	End       *Target    `json:"end,omitempty"`
}

// Modifier is one step of a target's chain. Type is "containing",
// "every", "grand", "ordinal" or "relative" for a scope; otherwise it is
// the spoken modifier, such as "inside" or "start of". Index counts
// ordinals from 1, and from the end when negative ("last" is -1). Offset
// counts relative scopes, negative for "previous".
type Modifier struct {
	Type   string `json:"type"`
	Scope  string `json:"scope,omitempty"`
	Index  int    `json:"index,omitempty"`
	Offset int    `json:"offset,omitempty"`
}

// Command is the semantic reading of a matched phrase, shared with the
// Elisp parser. An action's first target is inline; a second one, as in
// "bring air after bomb", is the Destination.
type Command struct {
	Command string `json:"command,omitempty"`
	Action  string `json:"action,omitempty"`
	Target
	Position    string  `json:"position,omitempty"`
	Destination *Target `json:"destination,omitempty"`
	Name        string  `json:"name,omitempty"`
	Formatter   string  `json:"formatter,omitempty"`
	Text        string  `json:"text,omitempty"`
	Language    string  `json:"language,omitempty"`
}

// actionSlots name the action word of a template that takes targets.
var actionSlots = []string{"action", "transfer", "exchange"}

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
	for _, slot := range actionSlots {
		if action, ok := m.Slots[slot]; ok {
			return p.actionCommand(action, m.Bindings), true
		}
	}
	if text, ok := m.Slots[FreeSlot]; ok {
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
		case "position":
			cmd.Position = b.Value
		}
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
	for _, b := range bs {
		switch b.Name {
		case "primitive":
			ends = append(ends, p.primitive(b.Sub))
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
	for _, b := range bs {
		switch b.Name {
		case "chain":
			for _, m := range b.Sub {
				t.Modifiers = append(t.Modifiers, p.modifier(m.Sub))
			}
		case "color":
			t.Color = b.Value
		case "letter":
			t.Letter = b.Value
		case "mark":
			t.Mark = b.Value
		}
	}
	switch {
	case t.Letter != "" && t.Color == "":
		t.Color = "default"
	case t.Letter == "" && t.Mark == "":
		t.Mark = "this"
	}
	return t
}

// modifier reads a mod rule's bindings.
func (p *Parser) modifier(bs []Binding) Modifier {
	m := Modifier{Type: "containing"}
	ordinal, last := 0, false
	for _, b := range bs {
		switch b.Name {
		case "modifier":
			return Modifier{Type: b.Value}
		case "kind":
			m.Scope = b.Sub[0].Value
		case "every", "grand":
			m.Type = b.Name
		case "ordinal":
			ordinal = p.file.Ordinals[b.Value]
		case "last":
			last = true
		case "relative":
			m.Type, m.Offset = "relative", 1
			if b.Value == "previous" {
				m.Offset = -1
			}
		}
	}
	switch {
	case m.Type == "relative":
		m.Offset *= max(ordinal, 1)
	case last:
		m.Type, m.Index = "ordinal", -max(ordinal, 1)
	case ordinal != 0:
		m.Type, m.Index = "ordinal", ordinal
	}
	return m
}
