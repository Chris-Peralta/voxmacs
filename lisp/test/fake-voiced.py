#!/usr/bin/env python3
"""Stand-in for voiced that replays a scenario, for bridge tests.

Usage: fake-voiced.py [HELPER FLAGS] SCENARIO.json [HELPER FLAGS]
The scenario is a list of steps:
  {"emit": {...}}       print a message; a "seq" of "current" becomes the last
                        set_vocabulary seq received, of "check" the last check_audio seq
  {"wait_vocab": N}     wait until N set_vocabulary messages arrived (each is acknowledged)
  {"wait_for": TYPE}    wait until a message of that type arrived
  {"sleep": SECONDS}
  {"stderr": TEXT}      print a line to stderr
  {"exit": CODE}
  {"signal": NUMBER}    kill itself with that signal
Received messages are appended, one per line, to SCENARIO.received.
"""
import json, sys, threading, time

path = next(a for a in sys.argv[1:] if a.endswith(".json"))
scenario = json.load(open(path))
log = open(path + ".received", "w")
vocabs, current, check, types = [0], [0], [0], set()
cond = threading.Condition()

def reader():
    for line in sys.stdin:
        log.write(line); log.flush()
        msg = json.loads(line)
        with cond:
            types.add(msg.get("type"))
            if msg.get("type") == "check_audio":
                check[0] = msg["seq"]
            cond.notify_all()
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
        elif m.get("seq") == "check":
            m["seq"] = check[0]
        with cond:
            print(json.dumps(m), flush=True)
    elif "wait_vocab" in step:
        with cond:
            cond.wait_for(lambda: vocabs[0] >= step["wait_vocab"], timeout=10)
    elif "wait_for" in step:
        with cond:
            cond.wait_for(lambda: step["wait_for"] in types, timeout=10)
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
