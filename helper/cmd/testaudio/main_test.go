package main

import (
	"path/filepath"
	"testing"

	"voxmacs/helper/internal/testset"
)

func TestEverySetHasAScriptWriter(t *testing.T) {
	sets, err := testset.ReadSets(filepath.Join("..", "..", ".."))
	if err != nil {
		t.Fatal(err)
	}
	listed := map[string]bool{}
	for _, s := range sets {
		listed[s.Name] = true
		if (scriptWriters[s.Name] == nil) == (s.Sample == nil) {
			t.Errorf("set %s needs a script writer or a sample, not both", s.Name)
		}
	}
	for name := range scriptWriters {
		if !listed[name] {
			t.Errorf("script writer %s is not in testdata/sets.json", name)
		}
	}
}
