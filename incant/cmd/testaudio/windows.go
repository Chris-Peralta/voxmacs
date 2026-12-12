package main

import (
	"encoding/json"
	"fmt"
	"math/rand"
	"os"
	"path/filepath"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/meanings"
	"voxmacs/helper/internal/testset"
)

const windowsPerPhrase = 6

// writeWindowsScript covers hat shapes and the extra colors, the window
// mark, and the split and tab commands, written to
// testdata/windows-script.json.
func writeWindowsScript() error {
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
	var cmds []testset.Command
	add := func(text string) error {
		if _, ok := parser.Parse(text); !ok {
			return fmt.Errorf("windows script: %q is not a command", text)
		}
		cmds = append(cmds, testset.Command{ID: len(cmds) + 1, Text: text, Vocabulary: "awake"})
		return nil
	}
	small := func() string { return spokenNumber(g, 1+r.Intn(4)) }
	action := func(t string) string {
		if r.Intn(4) == 0 {
			return pick(g.Slots["transfer"]) + " " + t + " " + pick(g.Slots["position"]) + " " + pick(g.Slots["letter"])
		}
		return pick(g.Slots["action"]) + " " + t
	}
	for range windowsPerPhrase {
		for _, shape := range g.Slots["shape"] {
			color := pick(append([]string{""}, g.Slots["color"]...))
			if color != "" {
				color += " "
			}
			if err := add(action(color + shape + " " + pick(g.Slots["letter"]))); err != nil {
				return err
			}
		}
		for _, color := range []string{"navy", "apricot"} {
			if err := add(action(color + " " + pick(g.Slots["letter"]))); err != nil {
				return err
			}
		}
		for _, mark := range []string{"this split ", "split ", "visible split ", "line split "} {
			if err := add(action(mark + small())); err != nil {
				return err
			}
		}
		for _, c := range []string{
			"split right", "split down", "split next", "split last", "split solo", "split max",
			"split rebalance", "split grow", "split shrink", "split grow " + small(), "split shrink " + small(),
			"go split " + small(), "tab next", "tab previous", "tab close", "tab open",
		} {
			if err := add(c); err != nil {
				return err
			}
		}
	}
	data, err := json.MarshalIndent(testset.Script{Seed: *seed, Commands: cmds}, "", " ")
	if err != nil {
		return err
	}
	return os.WriteFile(filepath.Join(*commands, "testdata", "windows-script.json"), append(data, '\n'), 0o644)
}
