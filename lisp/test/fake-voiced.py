#!/usr/bin/env python3
"""Stand-in for voiced that replays a scenario, for bridge tests.

Usage: fake-voiced.py SCENARIO.json
The scenario is a list of steps:
  {"emit": {...}}       print a message; a "seq" of "current" becomes the last seq received
  {"wait_vocab": N}     wait until N set_vocabulary messages arrived (each is acknowledged)
  {"sleep": SECONDS}
  {"stderr": TEXT}      print a line to stderr
  {"exit": CODE}
  {"signal": NUMBER}    kill itself with that signal
Received messages are appended, one per line, to SCENARIO.received.
"""
import json, sys, threading, time

scenario = json.load(open(sys.argv[1]))
log = open(sys.argv[1] + ".received", "w")
vocabs, current = [0], [0]
cond = threading.Condition()

def reader():
    for line in sys.stdin:
        log.write(line); log.flush()
        msg = json.loads(line)
        if msg.get("type") == "set_vocabulary":
            with cond:
                current[0] = msg["seq"]
                vocabs[0] += 1
                print(json.dumps({"type": "vocabulary_set", "seq": msg["seq"]}), flush=True)
                cond.notify_all()
        elif msg.get("type") == "shutdown":
            __import__("os")._exit(0)
    __import__("os")._exit(0)

threading.Thread(target=reader, daemon=True).start()
for step in scenario:
    if "emit" in step:
        m = dict(step["emit"])
        if m.get("seq") == "current":
            m["seq"] = current[0]
        with cond:
            print(json.dumps(m), flush=True)
    elif "wait_vocab" in step:
        with cond:
            cond.wait_for(lambda: vocabs[0] >= step["wait_vocab"], timeout=10)
    elif "stderr" in step:
        print(step["stderr"], file=sys.stderr, flush=True)
    elif "sleep" in step:
        time.sleep(step["sleep"])
    elif "signal" in step:
        sys.stdout.flush()
        __import__("os").kill(__import__("os").getpid(), step["signal"])
    elif "exit" in step:
        sys.stdout.flush()
        __import__("os")._exit(step["exit"])
while True:
    time.sleep(1)
