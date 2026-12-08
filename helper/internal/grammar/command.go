package grammar

import (
	"slices"
	"strings"
)

// Command names what a matched phrase does: its Action, or else its
// Command ("prose" for dictation, "wake", the drop phrase). Targets and
// arguments are read by the Elisp parser.
type Command struct {
	Command string `json:"command,omitempty"`
	Action  string `json:"action,omitempty"`
}

// Parser names the command of a phrase in one vocabulary.
type Parser struct {
	file    *File
	matcher *Matcher
	wake    string
	drop    string
}

func NewParser(f *File, b Base, vocabulary string) (*Parser, error) {
	m, err := NewMatcher(b, f.Vocabulary(vocabulary, b))
	if err != nil {
		return nil, err
	}
	return &Parser{file: f, matcher: m, wake: Normalize(b.Wake), drop: b.Drop}, nil
}

func (p *Parser) Matcher() *Matcher { return p.matcher }

// Parse rejects a phrase the vocabulary does not match, or one with a
// command whose template binds no action or command.
func (p *Parser) Parse(text string) (Command, bool) {
	m, ok := p.matcher.Match(text)
	if !ok {
		return Command{}, false
	}
	if drop := p.drop; m.Text == drop || strings.HasSuffix(m.Text, " "+drop) {
		return Command{Command: drop}, true
	}
	if m.Slots[FreeSlot] == m.Text {
		return Command{Command: "prose"}, true
	}
	cmd := p.name(m.Commands[0])
	switch {
	case cmd.Action != "":
		cmd.Command = ""
	case cmd.Command == "" && m.Text == p.wake:
		cmd.Command = "wake"
	case cmd.Command == "":
		return Command{}, false
	}
	for _, bs := range m.Commands[1:] {
		if c := p.name(bs); c.Action == "" && c.Command == "" {
			return Command{}, false
		}
	}
	return cmd, true
}

// name reads the action and the command bindings bs name, if any.
func (p *Parser) name(bs []Binding) Command {
	var cmd Command
	named := false
	for _, b := range bs {
		if cmd.Action == "" && slices.Contains(p.file.Meanings.Actions, b.Name) {
			cmd.Action = b.Value
		}
		if c, ok := p.file.Meanings.Commands[b.Name]; ok && !named {
			cmd.Command, named = c, true
			if c == "" {
				cmd.Command = b.Value
			}
		}
		if b.Name == Literal(b.Value) && !named {
			cmd.Command, named = b.Value, true
		}
	}
	return cmd
}
