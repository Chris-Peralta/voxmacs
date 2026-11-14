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
}

func NewParser(f *File, vocabulary, wake string) (*Parser, error) {
	m, err := NewMatcher(f.Vocabulary(vocabulary, wake))
	if err != nil {
		return nil, err
	}
	return &Parser{file: f, matcher: m, wake: Normalize(wake)}, nil
}

func (p *Parser) Matcher() *Matcher { return p.matcher }

// Parse rejects a phrase the vocabulary does not match, or one whose
// template binds no action or command.
func (p *Parser) Parse(text string) (Command, bool) {
	m, ok := p.matcher.Match(text)
	if !ok {
		return Command{}, false
	}
	if drop := p.file.Drop; m.Text == drop || strings.HasSuffix(m.Text, " "+drop) {
		return Command{Command: drop}, true
	}
	if m.Slots[FreeSlot] == m.Text {
		return Command{Command: "prose"}, true
	}
	var cmd Command
	named := false
	for _, b := range m.Bindings {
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
	switch {
	case cmd.Action != "":
		cmd.Command = ""
	case cmd.Command == "" && m.Text == p.wake:
		cmd.Command = "wake"
	case cmd.Command == "":
		return Command{}, false
	}
	return cmd, true
}
