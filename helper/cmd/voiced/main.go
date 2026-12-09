// Command voiced listens to the microphone and reports recognized commands
// to Emacs as JSON lines on stdout (internal/protocol).
package main

import (
	"context"
	"flag"
	"fmt"
	"io"
	"log"
	"os"
	"os/signal"
	"path/filepath"
	"syscall"

	"voxmacs/helper/base"
	"voxmacs/helper/internal/audio"
	"voxmacs/helper/internal/protocol"
	"voxmacs/helper/internal/recognizer"
	"voxmacs/helper/internal/wav"
)

var version = "0.0.3"

var (
	input     = flag.String("input", "", "read audio from a WAV file, or raw 16 kHz 16-bit PCM from stdin with -, instead of the microphone")
	realtime  = flag.Bool("realtime", true, "with -input, play the file in real time")
	fast      = flag.Bool("fast", false, "with -input, decode as fast as possible")
	mode      = flag.String("mode", "ctc", "recognizer mode: ctc, kws or hotwords")
	modelDir  = flag.String("model", "", "model directory (default: models/<default model for mode> next to the binary)")
	bpe       = flag.String("bpe-model", "", "sentencepiece model, if the model directory lacks bpe.model")
	vadModel  = flag.String("vad-model", "", "Silero VAD model for the hotwords and ctc modes (default: models/silero_vad.onnx next to the binary)")
	threads   = flag.Int("threads", 2, "recognizer threads")
	frontEnd  = flag.String("front-end", "normalize", "process input before recognition: highpass, normalize, both joined by +, or none")
	silence   = flag.Float64("trailing-silence", 0.9, "seconds of silence that end an utterance (hotwords, ctc); must exceed the model lookahead")
	thresh    = flag.Float64("threshold", 0, "keyword trigger threshold (kws)")
	score     = flag.Float64("keywords-score", 0, "keyword boost (kws)")
	margin    = flag.Float64("switch-margin", 0.05, "seconds after a phrase where replay starts on a vocabulary switch")
	record    = flag.String("record", "", "also write all captured audio to this WAV file")
	dictArg   = flag.String("dictation-model", "", "Parakeet or Moonshine model directory for dictated words (default: models/"+defaultDictation+" next to the binary, if present; none: use the command graph)")
	vocabArg  = flag.String("vocabulary", "", "JSON file holding a set_vocabulary message to apply at start; needed with -input -, where stdin carries audio")
	parseOnly = flag.Bool("parse-only", false, "load no model and open no microphone: only take vocabularies and answer parse requests")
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
	out := protocol.NewWriter(os.Stdout)
	os.Exit(run(out, logger))
}

func run(out *protocol.Writer, logger *log.Logger) int {
	if *parseOnly {
		return serveParses(os.Stdin, out, logger)
	}
	fail := func(code string, err error) int {
		out.Send(protocol.Out{Type: "error", Code: code, Message: err.Error()})
		logger.Print(err)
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
	out.Send(protocol.Out{Type: "hello", Protocol: protocol.Version, Recognizer: "sherpa", Mode: *mode, Version: version, Dictation: dict != ""})
	rec, err := recognizer.New(recognizer.Config{
		Mode: *mode, ModelDir: dir, BPEModel: *bpe, VADModel: *vadModel, Int8: true, Threads: *threads,
		TrailingSilence: float32(*silence), Threshold: float32(*thresh), KeywordsScore: float32(*score),
		SwitchMargin: float32(*margin), DictationModel: dict, FrontEnd: *frontEnd,
	})
	if err != nil {
		return fail("model_unavailable", err)
	}
	defer rec.Close()

	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	sig := make(chan os.Signal, 1)
	signal.Notify(sig, syscall.SIGTERM, syscall.SIGINT)

	var src audio.Source
	if *input != "" {
		src, err = audio.NewFileSource(*input, os.Stdin, *realtime)
		if err != nil {
			return fail("input_unavailable", err)
		}
	} else {
		src = &audio.Mic{Logger: logger}
	}
	// A file plays from the moment the first vocabulary is set, so its
	// timeline lines up with listening; the microphone starts at once.
	var samples <-chan []float32
	startSource := func() error {
		var err error
		samples, err = src.Start(ctx)
		return err
	}
	if *input == "" {
		if err := startSource(); err != nil {
			return fail("mic_unavailable", err)
		}
	}
	defer src.Close()

	control := make(chan protocol.In, 1)
	if *vocabArg != "" {
		f, err := os.Open(*vocabArg)
		if err != nil {
			return fail("bad_vocabulary", err)
		}
		initial := make(chan protocol.In, 1)
		protocol.Read(f, initial)
		f.Close()
		if m, ok := <-initial; ok {
			control <- m
		}
	}
	if *input != "-" {
		go func() {
			in := make(chan protocol.In)
			go protocol.Read(os.Stdin, in)
			for m := range in {
				control <- m
			}
			close(control)
		}()
	}
	out.Send(protocol.Out{Type: "ready"})

	var recording *wav.Recorder
	if *record != "" {
		recording, err = wav.NewRecorder(*record)
		if err != nil {
			return fail("record_failed", err)
		}
		defer recording.Close()
	}

	haveVocab := false
	heardWith := base.Default()
	ps := newParsers()
	var heard int64 // samples received
	var micSilence *audio.SilenceCheck
	// The input level is reported after the microphone's first seconds
	// and on request, over the seconds that follow the request; a
	// requested report carries the request's seq.
	var level *audio.Level
	var levelSeq *int64
	if *input == "" {
		micSilence = &audio.SilenceCheck{Samples: 3 * audio.Rate}
		level = &audio.Level{}
	}
	for {
		select {
		case <-sig:
			return 0
		case m, ok := <-control:
			if !ok {
				logger.Print("stdin closed, exiting")
				return 0
			}
			switch m.Type {
			case "shutdown":
				return 0
			case "set_base":
				if m.Base != nil {
					heardWith = base.Default().Changed(*m.Base)
				}
			case "set_vocabulary":
				v := recognizer.Vocabulary{Seq: m.Seq, Name: m.Name, Grammar: m.Grammar, Base: heardWith}
				if err := ps.set(v, rec.SetVocabulary); err != nil {
					out.Send(protocol.Out{Type: "error", Code: "bad_vocabulary", Seq: protocol.Int(m.Seq), Message: err.Error()})
					continue
				}
				out.Send(protocol.Out{Type: "vocabulary_set", Seq: protocol.Int(m.Seq)})
				if !haveVocab && *input != "" {
					if err := startSource(); err != nil {
						return fail("input_unavailable", err)
					}
				}
				haveVocab = true
			case "warm_vocabulary":
				if w, ok := rec.(recognizer.Warmer); ok {
					w.Warm(recognizer.Vocabulary{Seq: m.Seq, Name: m.Name, Grammar: m.Grammar, Base: heardWith})
				}
			case "parse":
				answer(out, ps, m)
			case "check_audio":
				level, levelSeq = &audio.Level{}, protocol.Int(m.Seq)
			case "invalid":
				logger.Printf("ignoring malformed message: %s", m.Name)
			}
		case s, ok := <-samples:
			if !ok {
				samples = nil
				continue
			}
			if len(s) == 0 {
				out.Send(protocol.Out{Type: "input_finished"})
				continue
			}
			heard += int64(len(s))
			if micSilence != nil && micSilence.Silent(s) {
				out.Send(protocol.Out{Type: "error", Code: "mic_silent", Message: "the microphone sent only digital silence for 3 s: " +
					"it may be muted or the wrong input, or on macOS this Emacs may lack microphone permission"})
			}
			if level != nil {
				level.Add(s)
				if level.Seconds() >= levelSeconds {
					r := level.Report()
					logger.Printf("audio: speech %.1f dBFS, noise %.1f dBFS, peak %.1f dBFS, clipped %.3f%%, problems %v",
						r.SpeechDB, r.NoiseDB, r.PeakDB, 100*r.Clipped, r.Problems)
					out.Send(protocol.Out{Type: "audio_level", Seq: levelSeq, Level: &r})
					level, levelSeq = nil, nil
				}
			}
			if recording != nil {
				if err := recording.Write(s); err != nil {
					return fail("record_failed", err)
				}
			}
			if !haveVocab {
				continue
			}
			results, err := rec.Accept(s)
			if err != nil {
				return fail("recognizer_failed", err)
			}
			for _, r := range results {
				send(out, r, heard, ps, logger)
			}
		}
	}
}

// send reports a result, a final one with the commands the vocabulary
// it was heard with parses it into. Times are milliseconds of audio
// since the helper started listening; latency is how long after the end
// of speech, in audio time, the result went out.
func send(out *protocol.Writer, r recognizer.Result, heard int64, ps *parsers, logger *log.Logger) {
	m := protocol.Out{Text: r.Text, Seq: protocol.Int(r.Seq), StartMs: protocol.Int(r.StartMs), EndMs: protocol.Int(r.EndMs)}
	switch {
	case !r.Final:
		m.Type = "partial"
		m.StartMs, m.EndMs = nil, nil
	case r.Rejected:
		m.Type = "rejected"
	default:
		m.Type = "phrase"
		m.LatencyMs = protocol.Int(heard*1000/recognizer.Rate - r.EndMs)
		m.Confidence = r.Confidence
		m.Alternatives = r.Alternatives
		if p := ps.bySeq[r.Seq]; p != nil {
			if said, ok := p.parse(r.Text); ok {
				m.Commands = said
			} else {
				// The recognizer's matcher accepted it: a bug.
				logger.Printf("bug: the parser rejects %q, which the recognizer accepted", r.Text)
				m.Type = "rejected"
			}
		}
	}
	if err := out.Send(m); err != nil {
		fmt.Fprintln(os.Stderr, "voiced: stdout:", err)
		os.Exit(1)
	}
}

// answer answers a parse request with the commands its text says, none
// when it says none.
func answer(out *protocol.Writer, ps *parsers, m protocol.In) {
	reply := protocol.Out{Type: "parsed", ID: protocol.Int(m.ID)}
	if p := ps.named(m.Name); p == nil {
		reply.Code, reply.Message = "no_vocabulary", fmt.Sprintf("no vocabulary %q set", m.Name)
	} else if said, ok := p.parse(m.Text); ok {
		reply.Commands = said
	}
	out.Send(reply)
}

// serveParses answers parse requests, with no model and no microphone.
func serveParses(r io.Reader, out *protocol.Writer, logger *log.Logger) int {
	out.Send(protocol.Out{Type: "hello", Protocol: protocol.Version, Version: version, ParseOnly: true})
	in := make(chan protocol.In)
	go protocol.Read(r, in)
	out.Send(protocol.Out{Type: "ready"})
	heardWith := base.Default()
	ps := newParsers()
	for m := range in {
		switch m.Type {
		case "shutdown":
			return 0
		case "set_base":
			if m.Base != nil {
				heardWith = base.Default().Changed(*m.Base)
			}
		case "set_vocabulary":
			if err := ps.set(recognizer.Vocabulary{Seq: m.Seq, Name: m.Name, Grammar: m.Grammar, Base: heardWith}, nil); err != nil {
				out.Send(protocol.Out{Type: "error", Code: "bad_vocabulary", Seq: protocol.Int(m.Seq), Message: err.Error()})
				continue
			}
			out.Send(protocol.Out{Type: "vocabulary_set", Seq: protocol.Int(m.Seq)})
		case "parse":
			answer(out, ps, m)
		case "invalid":
			logger.Printf("ignoring malformed message: %s", m.Name)
		}
	}
	logger.Print("stdin closed, exiting")
	return 0
}

func exists(path string) bool {
	_, err := os.Stat(path)
	return err == nil
}
