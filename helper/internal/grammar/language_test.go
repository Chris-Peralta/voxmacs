package grammar

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

// TestTemplateLanguage runs the template language's conformance cases.
func TestTemplateLanguage(t *testing.T) {
	data, err := os.ReadFile(filepath.Join("..", "..", "schema", "template-conformance.json"))
	if err != nil {
		t.Fatal(err)
	}
	var conf struct {
		Cases []struct {
			Template string
			Lists    map[string][]string
			Rules    map[string][]string
			Accepts  []string
			Rejects  []string
			Error    string
		}
	}
	if err := json.Unmarshal(data, &conf); err != nil {
		t.Fatal(err)
	}
	b := shipped(t)
	b.Drop, b.Separator, b.Ender = "", "", ""
	for _, c := range conf.Cases {
		m, err := NewMatcher(b, plain(c.Lists, c.Rules, c.Template))
		switch {
		case c.Error != "" && (err == nil || !strings.Contains(err.Error(), c.Error)):
			t.Errorf("%q: want an error saying %q, got %v", c.Template, c.Error, err)
			continue
		case c.Error != "":
			continue
		case err != nil:
			t.Errorf("%q: %v", c.Template, err)
			continue
		}
		for _, p := range c.Accepts {
			if _, ok := m.Match(p); !ok {
				t.Errorf("%q rejects %q", c.Template, p)
			}
		}
		for _, p := range c.Rejects {
			if _, ok := m.Match(p); ok {
				t.Errorf("%q accepts %q", c.Template, p)
			}
		}
	}
}
