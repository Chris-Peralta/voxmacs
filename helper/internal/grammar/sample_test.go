package grammar

import (
	"math/rand"
	"strings"
	"testing"
)

func TestSampledPhrasesSayTheEntry(t *testing.T) {
	f, err := Load(repoFile(t, "vocabulary.json"))
	if err != nil {
		t.Fatal(err)
	}
	f.Slots["snippet"] = []string{"loop"}
	noDrop := shipped(t)
	noDrop.Drop = ""
	m, err := NewMatcher(noDrop, f.Vocabulary("code", noDrop))
	if err != nil {
		t.Fatal(err)
	}
	p, err := NewParser(f, shipped(t), "code")
	if err != nil {
		t.Fatal(err)
	}
	r := rand.New(rand.NewSource(1))
	for _, slot := range []string{"lookup", "action", "snippet", "codescope", "rowcommand"} {
		for _, e := range f.Slots[slot] {
			for range 5 {
				phrase, ok := m.Sample(r, slot, e)
				if !ok {
					t.Fatalf("no phrase says %s %q", slot, e)
				}
				if _, ok := p.Parse(phrase); !ok || !strings.Contains(" "+phrase+" ", " "+e+" ") {
					t.Errorf("%s %q: sampled %q", slot, e, phrase)
				}
			}
		}
	}
	if phrase, ok := m.Sample(r, "customcommand", "git stage"); !ok || phrase != "git stage" {
		t.Errorf("sampled %q for a runtime slot's entry", phrase)
	}
	if phrase, ok := m.Sample(r, Literal("funky"), "funky"); !ok || !strings.HasPrefix(phrase, "funky ") {
		t.Errorf("sampled %q for a literal", phrase)
	}
	if _, ok := m.Sample(r, "no such slot", "anything"); ok {
		t.Error("sampled a slot no template names")
	}
}
