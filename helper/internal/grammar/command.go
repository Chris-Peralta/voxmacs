package grammar

// Target is what an action acts on: a hat (color and letter) or a mark,
// optionally widened to a scope and by a modifier such as "head". A range
// ("air past bomb") runs from the target through End. With Every, it is
// each instance of that scope in the target. A list ("air and bomb") has
// only Items.
type Target struct {
	Items    []Target `json:"items,omitempty"`
	Every    string   `json:"every,omitempty"`
	Modifier string   `json:"modifier,omitempty"`
	Scope    string   `json:"scope,omitempty"`
	Color    string   `json:"color,omitempty"`
	Letter   string   `json:"letter,omitempty"`
	Mark     string   `json:"mark,omitempty"`
	End      *Target  `json:"end,omitempty"`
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
			return actionCommand(action, m.Bindings), true
		}
	}
	if text, ok := m.Slots[FreeSlot]; ok {
		return Command{Command: "dictate", Formatter: m.Slots["formatter"], Text: text}, true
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

func actionCommand(action string, bs []Binding) Command {
	cmd := Command{Action: action}
	var targets []Target
	for _, b := range bs {
		switch b.Name {
		case "target":
			targets = append(targets, list(b.Sub))
		case "span":
			targets = append(targets, span(b.Sub))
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

// list reads a target rule's bindings: one item, or several joined by
// "and".
func list(bs []Binding) Target {
	var items []Target
	for _, b := range bs {
		switch b.Name {
		case "item":
			items = append(items, item(b.Sub))
		case "span":
			items = append(items, span(b.Sub))
		}
	}
	if len(items) == 1 {
		return items[0]
	}
	return Target{Items: items}
}

// item reads a span, or "every <scope>" in a span that defaults to "this".
func item(bs []Binding) Target {
	t := Target{Mark: "this"}
	every := ""
	for _, b := range bs {
		switch b.Name {
		case "span":
			t = span(b.Sub)
		case "scope":
			every = b.Value
		}
	}
	t.Every = every
	return t
}

// span reads one primitive, or two around "past", the first defaulting
// to "this".
func span(bs []Binding) Target {
	var ends []Target
	ranged := false
	for _, b := range bs {
		switch b.Name {
		case "primitive":
			ends = append(ends, primitive(b.Sub))
		case "range":
			ranged = true
			if len(ends) == 0 {
				ends = append(ends, Target{Mark: "this"})
			}
		}
	}
	t := ends[0]
	if ranged {
		t.End = &ends[1]
	}
	return t
}

func primitive(bs []Binding) Target {
	var t Target
	for _, b := range bs {
		switch b.Name {
		case "modifier":
			t.Modifier = b.Value
		case "scope":
			t.Scope = b.Value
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
