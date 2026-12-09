//go:build !linux

package main

import (
	"os"
	"syscall"
)

func redirectOutput(f *os.File) {
	syscall.Dup2(int(f.Fd()), 1)
	syscall.Dup2(int(f.Fd()), 2)
}
