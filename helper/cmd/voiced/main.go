// Command voiced listens to the microphone and reports recognized commands
// to its client over stdin and stdout, in JSON-RPC (internal/protocol).
package main

import (
	"context"
	"errors"
	"flag"
	"io"
	"log"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"voxmacs/helper/internal/audio"
	"voxmacs/helper/internal/protocol"
	"voxmacs/helper/internal/recognizer"
)

var version = "0.0.3"

var (
	input      = flag.String("input", "", "read audio from a WAV file, or raw 16 kHz 16-bit PCM from stdin with -, instead of the microphone")
	realtime   = flag.Bool("realtime", true, "with -input, play the file in real time")
	fast       = flag.Bool("fast", false, "with -input, decode as fast as possible")
	mode       = flag.String("mode", "ctc", "recognizer mode: ctc, kws or hotwords")
	modelDir   = flag.String("model", "", "model directory (default: models/<default model for mode> next to the binary)")
	bpe        = flag.String("bpe-model", "", "sentencepiece model, if the model directory lacks bpe.model")
	vadModel   = flag.String("vad-model", "", "Silero VAD model for the hotwords and ctc modes (default: models/silero_vad.onnx next to the binary)")
	threads    = flag.Int("threads", 2, "recognizer threads")
	frontEnd   = flag.String("front-end", "normalize", "process input before recognition: highpass, normalize, both joined by +, or none")
	silence    = flag.Float64("trailing-silence", 0.9, "seconds of silence that end an utterance (hotwords, ctc); must exceed the model lookahead")
	thresh     = flag.Float64("threshold", 0, "keyword trigger threshold (kws)")
	score      = flag.Float64("keywords-score", 0, "keyword boost (kws)")
	margin     = flag.Float64("switch-margin", 0.05, "seconds after a phrase where replay starts on a vocabulary switch")
	record     = flag.String("record", "", "also write all captured audio to this WAV file")
	dictArg    = flag.String("dictation-model", "", "Parakeet or Moonshine model directory for dictated words (default: models/"+defaultDictation+" next to the binary, if present; none: use the command graph)")
	vocabArg   = flag.String("vocabulary", "", "JSON file holding setGrammar's params to apply at start; needed with -input -, where stdin carries audio")
	graphCache = flag.String("graph-cache", "", "directory keeping built graphs across runs (default: voxmacs/graphs in the user's cache directory; none: keep none)")
	parseOnly  = flag.Bool("parse-only", false, "load no model and open no microphone: only take vocabularies and answer parse requests")
)

const defaultDictation = "sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8"

// levelSeconds is how much audio an input level report covers.
const levelSeconds = 5

var defaultModels = map[string]string{
	"kws":      "sherpa-onnx-kws-zipformer-gigaspeech-3.3M-2024-01-01",
	"hotwords": "sherpa-onnx-streaming-zipformer-en-20M-2023-02-17",
	"ctc":      "sherpa-onnx-nemo-streaming-fast-conformer-ctc-en-480ms",
}

func main() {
	flag.Parse()
	if *fast {
		*realtime = false
	}
	logger := log.New(os.Stderr, "voiced: ", log.Lmicroseconds)
	os.Exit(run(protocol.NewConn(os.Stdin, os.Stdout), logger))
}

// read sends the client's messages to msgs, and closes it when the
// client is gone.
func read(conn *protocol.Conn, logger *log.Logger, msgs chan<- protocol.Message) {
	defer close(msgs)
	for {
		m, err := conn.Read()
		var perr *protocol.Error
		if errors.As(err, &perr) {
			logger.Printf("ignoring a malformed message: %v", err)
			continue
		}
		if err != nil {
			if err != io.EOF {
				logger.Printf("stdin: %v", err)
			}
			return
		}
		msgs <- m
	}
}

func run(conn *protocol.Conn, logger *log.Logger) int {
	e := newEngine(conn, logger)
	e.silence = *silence
	msgs := make(chan protocol.Message)
	if *input != "-" {
		go read(conn, logger, msgs)
	}
	if *parseOnly {
		e.caps = protocol.Capabilities{ParseOnly: true}
		for m := range msgs {
			e.handle(m)
			if e.done {
				return 0
			}
		}
		logger.Print("stdin closed, exiting")
		return 0
	}
	fail := func(code string, err error) int {
		e.log("error", code, "%v", err)
		return 1
	}
	exe, _ := os.Executable()
	models := filepath.Join(filepath.Dir(exe), "models")
	dir := *modelDir
	if dir == "" {
		dir = filepath.Join(models, defaultModels[*mode])
	}
	if *vadModel == "" {
		*vadModel = filepath.Join(models, "silero_vad.onnx")
	}
	dict := *dictArg
	switch {
	case dict == "none":
		dict = ""
	case dict == "":
		if p := filepath.Join(models, defaultDictation); exists(p) {
			dict = p
		}
	}
	if dict != "" {
		logger.Printf("dictation model %s", dict)
	}
	e.caps = protocol.Capabilities{Recognizer: "sherpa", Mode: *mode, FrontEnd: *frontEnd, Dictation: dict != ""}
	graphs := ""
	if *graphCache != "none" {
		graphs = *graphCache
		if graphs == "" {
			if d, err := os.UserCacheDir(); err == nil {
				graphs = filepath.Join(d, "voxmacs", "graphs")
			}
		}
	}
	type loaded struct {
		rec recognizer.Recognizer
		err error
	}
	load := make(chan loaded, 1)
	go func() {
		rec, err := recognizer.New(recognizer.Config{
			Mode: *mode, ModelDir: dir, BPEModel: *bpe, VADModel: *vadModel, Int8: true, Threads: *threads,
			TrailingSilence: float32(*silence), Threshold: float32(*thresh), KeywordsScore: float32(*score),
			SwitchMargin: float32(*margin), DictationModel: dict, FrontEnd: *frontEnd, GraphCache: graphs,
		})
		load <- loaded{rec, err}
	}()
	// initialize is answered while the models load; the rest waits.
	var queued []protocol.Message
	for e.rec == nil {
		select {
		case m, ok := <-msgs:
			if !ok {
				return 0
			}
			if m.Method == "initialize" {
				e.handle(m)
			} else {
				queued = append(queued, m)
			}
		case l := <-load:
			if l.err != nil {
				return fail("model_unavailable", l.err)
			}
			e.rec = l.rec
		}
	}
	defer e.rec.Close()

	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	sig := make(chan os.Signal, 1)
	signal.Notify(sig, syscall.SIGTERM, syscall.SIGINT)

	if *input != "" {
		src, err := audio.NewFileSource(*input, os.Stdin, *realtime)
		if err != nil {
			return fail("input_unavailable", err)
		}
		e.source = src
		// A file plays from the moment there is a vocabulary, so its
		// timeline lines up with listening.
		e.startFile = e.startInput
	} else {
		e.micSilence = &audio.SilenceCheck{Samples: 3 * audio.Rate}
		e.level = &audio.Level{}
		if err := e.openMicrophone(&audio.Mic{Logger: logger}); err != nil {
			return fail("mic_unavailable", err)
		}
	}
	defer e.source.Close()
	defer e.stopInput()
	if *record != "" {
		if err := e.record(*record); err != nil {
			return fail("record_failed", err)
		}
	}
	defer e.record("")
	if *vocabArg != "" {
		data, err := os.ReadFile(*vocabArg)
		if err != nil {
			return fail("bad_vocabulary", err)
		}
		e.initialized = true
		if err := e.request("setGrammar", data); err != nil {
			return fail("bad_vocabulary", err)
		}
	}
	for _, m := range queued {
		e.handle(m)
	}
	for !e.done {
		select {
		case <-ctx.Done():
			return 0
		case <-sig:
			return 0
		case m, ok := <-msgs:
			if !ok {
				logger.Print("stdin closed, exiting")
				return 0
			}
			e.handle(m)
		case r := <-e.builds:
			e.finished(r)
		case s, ok := <-e.reading():
			if !ok {
				e.samples = nil
				continue
			}
			e.audio(s)
		}
	}
	return 0
}

func exists(path string) bool {
	_, err := os.Stat(path)
	return err == nil
}
