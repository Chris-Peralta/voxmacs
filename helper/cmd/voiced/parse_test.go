package main

import (
	"bytes"
	"encoding/json"
	"errors"
	"io"
	"log"
	"path/filepath"
	"strings"
	"testing"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/grammar"
	"voxmacs/helper/internal/protocol"
	"voxmacs/helper/internal/recognizer"
)

// serve runs voiced -parse-only on the messages in, and returns what
// it answers.
func serve(t *testing.T, in ...any) []map[string]any {
	t.Helper()
	var lines []string
	for _, m := range in {
		data, err := json.Marshal(m)
		if err != nil {
			t.Fatal(err)
		}
		lines = append(lines, string(data))
	}
	var out bytes.Buffer
	if code := serveParses(strings.NewReader(strings.Join(lines, "\n")+"\n"), protocol.NewWriter(&out), log.New(io.Discard, "", 0)); code != 0 {
		t.Fatalf("exit %d", code)
	}
	var got []map[string]any
	for _, line := range strings.Split(strings.TrimSpace(out.String()), "\n") {
		var m map[string]any
		if err := json.Unmarshal([]byte(line), &m); err != nil {
			t.Fatal(err)
		}
		got = append(got, m)
	}
	return got
}

func TestParseOnlyAnswersWithCommands(t *testing.T) {
	f, err := grammar.Load(filepath.Join("..", "..", "..", "grammar", "vocabulary.json"))
	if err != nil {
		t.Fatal(err)
	}
	awake := f.Vocabulary("awake", base.Default())
	got := serve(t,
		map[string]any{"type": "set_vocabulary", "seq": 1, "name": "awake", "grammar": awake},
		map[string]any{"type": "parse", "id": 7, "name": "awake", "text": "chuck air then scroll down three"},
		map[string]any{"type": "parse", "id": 8, "name": "awake", "text": "chuck"},
		map[string]any{"type": "parse", "id": 9, "name": "dictation", "text": "hello"},
		map[string]any{"type": "shutdown"})
	if got[0]["type"] != "hello" || got[0]["parse_only"] != true {
		t.Errorf("hello: %v", got[0])
	}
	var parsed []map[string]any
	for _, m := range got {
		if m["type"] == "parsed" {
			parsed = append(parsed, m)
		}
	}
	if len(parsed) != 3 {
		t.Fatalf("answers: %v", got)
	}
	commands, _ := parsed[0]["commands"].([]any)
	if parsed[0]["id"] != 7.0 || len(commands) != 2 {
		t.Fatalf("chuck air then scroll down three: %v", parsed[0])
	}
	reading := func(i int) map[string]any {
		return commands[i].(map[string]any)["command"].(map[string]any)["meanings"].(map[string]any)
	}
	if reading(0)["action"] != "chuck" || reading(1)["command"] != "scroll down" {
		t.Errorf("meanings: %v, %v", reading(0), reading(1))
	}
	if words := commands[1].(map[string]any)["words"]; words != "scroll down three" {
		t.Errorf("the second command's words: %v", words)
	}
	if parsed[1]["id"] != 8.0 || parsed[1]["commands"] != nil {
		t.Errorf("chuck alone: %v", parsed[1])
	}
	if parsed[2]["code"] != "no_vocabulary" {
		t.Errorf("a vocabulary never set: %v", parsed[2])
	}
}

func TestAVocabularyTheRecognizerRefusesIsNotParsedWith(t *testing.T) {
	f, err := grammar.Load(filepath.Join("..", "..", "..", "grammar", "vocabulary.json"))
	if err != nil {
		t.Fatal(err)
	}
	vocabulary := func(seq int64, name string) recognizer.Vocabulary {
		return recognizer.Vocabulary{Seq: seq, Name: name, Grammar: f.Vocabulary(name, base.Default()), Base: base.Default()}
	}
	ps := newParsers()
	for i, name := range []string{"awake", "asleep"} {
		if err := ps.set(vocabulary(int64(i+1), name), nil); err != nil {
			t.Fatal(err)
		}
	}
	refuse := func(recognizer.Vocabulary) error { return errors.New("no graph") }
	if err := ps.set(vocabulary(3, "awake"), refuse); err == nil {
		t.Fatal("the refused vocabulary was set")
	}
	if ps.named("awake") != nil {
		t.Error("parses by the refused vocabulary's name")
	}
	if _, ok := ps.named("").parse("chuck air"); ok {
		t.Error("parses with the refused vocabulary as the last set")
	}
}
