package grammar

// Command is the semantic reading of a matched phrase, shared with the Elisp parser.
type Command struct {
	Command   string `json:"command,omitempty"`
	Action    string `json:"action,omitempty"`
	Scope     string `json:"scope,omitempty"`
	Color     string `json:"color,omitempty"`
	Letter    string `json:"letter,omitempty"`
	Mark      string `json:"mark,omitempty"`
	Name      string `json:"name,omitempty"`
	Formatter string `json:"formatter,omitempty"`
	Text      string `json:"text,omitempty"`
}

// Parser reads a phrase in one vocabulary into a Command.
type Parser struct {
	file    *File
	matcher *Matcher
	wake    string
}

func NewParser(f *File, vocabulary, wake string) (*Parser, error) {
	slots, templates := f.Vocabulary(vocabulary, wake)
	m, err := NewMatcher(slots, templates)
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
	if action, ok := m.Slots["action"]; ok {
		cmd := Command{Action: action, Scope: m.Slots["scope"]}
		if letter, ok := m.Slots["letter"]; ok {
			cmd.Color, cmd.Letter = m.Slots["color"], letter
			if cmd.Color == "" {
				cmd.Color = "default"
			}
		} else if cmd.Mark = m.Slots["mark"]; cmd.Mark == "" {
			cmd.Mark = "this"
		}
		return cmd, true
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
