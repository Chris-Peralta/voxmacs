package testset

import (
	"os"
	"path/filepath"
	"testing"
)

// Tome's words, sets and clips sit beside Incant until the tools take a
// command set's directory as a flag. Only the measurement tools and the
// tests of Tome's data name it.

// TomeDir is Tome's directory, beside Incant's.
func TomeDir(incant string) string { return filepath.Join(incant, "..", "tome") }

// TomeFile is a file of Tome's for a test run in one of Incant's package
// directories. The test skips when Tome is not beside Incant.
func TomeFile(t testing.TB, parts ...string) string {
	t.Helper()
	path := filepath.Join(append([]string{TomeDir(filepath.Join("..", ".."))}, parts...)...)
	if _, err := os.Stat(path); err != nil {
		t.Skip("Tome is not beside Incant:", err)
	}
	return path
}

// Fixture is a file of Incant's fixture grammar for a test run in one of
// its package directories.
func Fixture(parts ...string) string {
	return filepath.Join(append([]string{"..", "..", "testdata", "fixture"}, parts...)...)
}
