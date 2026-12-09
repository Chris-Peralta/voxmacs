package main

import (
	"os"
	"syscall"
)

// redirectOutput sends the process's stdout and stderr to f, so the
// recognizer's own messages reach the daemon's log.
func redirectOutput(f *os.File) {
	syscall.Dup3(int(f.Fd()), 1, 0)
	syscall.Dup3(int(f.Fd()), 2, 0)
}
