#!/usr/bin/env python3
"""Deterministic AI for the offline tests of dojo.el.

Reads a prompt from standard input and prints the answer that its role and
the DOJO_TEST_MODE in it ask for.
"""

import json
import sys
import time


def say(text: str) -> None:
    sys.stdout.write(text)
    sys.stdout.flush()


def stream_exercise(reply: str) -> None:
    """Print one exercise piece by piece."""
    start = 0
    for end in (reply.index('"instructions"'), reply.index('"reference_solution"'),
                reply.index('"solution_code"'), reply.index('"test_code"'),
                len(reply) - 1, len(reply)):
        time.sleep(0.1)
        say(reply[start:end])
        start = end


def answer(text: str) -> None:
    if "FAKE_CMD:SLOW_STREAM" in text:
        say("chunk-1 ")
        # Wait briefly so the client can cancel mid-stream, then emit a late chunk.
        time.sleep(0.25)
        say("LATE-CHUNK-AFTER-CANCEL")
        return

    if "FAKE_CMD:MULTI_CHUNK" in text:
        for part in ("Hint: ", "check the pointer ", "before '='."):
            say(part)
            time.sleep(0.01)
        return

    # Match role prompts after explicit fixture commands.
    if "DOJO_TEST_MODE:CLARIFY" in text and "Learner answer:" not in text:
        reply = json.dumps(
            {
                "status": "clarify",
                "question": "Should repeated flags overwrite or append?",
            }
        )
        say(reply)
        return

    if "DOJO_TEST_MODE:NON_OBJECT_JSON" in text:
        say('["not","an","object"]')
        return

    if "DOJO_TEST_MODE:BAD_FILENAME" in text:
        say(
            json.dumps(
                {
                    "status": "kata",
                    "title": "Bad path",
                    "lang": "c",
                    "recipe": "c-compile-run",
                    "solution_file": "../bad.c",
                    "test_file": "test_solution.c",
                    "instructions": "bad",
                    "reference_solution": "int y;",
                    "solution_code": "int x;",
                    "test_code": "int main(void){return 0;}",
                }
            )
        )
        return

    if "DOJO_TEST_MODE:INVALID_KATA" in text:
        say('{"status":"kata","title":"Incomplete"}')
        return

    activity = "DOJO_TEST_MODE:ACTIVITY" in text
    if activity or "DOJO_TEST_MODE:GEN_KATA" in text or "DOJO_ROLE:KATA_SENSEI" in text:
        title = (
            "Follow-up: parse short and long CLI flags"
            if "DOJO_VARIANT:FOLLOW_UP" in text
            else "Split a long CLI option with borrowed views"
        )
        reply = json.dumps(
            {
                "status": "kata",
                "title": title,
                "lang": "c",
                "recipe": "c-compile-run",
                "solution_file": "solution.c",
                "test_file": "test_solution.c",
                "test_cmd": "cc -Wall -Wextra -g solution.c test_solution.c -o run && ./run",
                "instructions": (
                    "Return the index of '=' in `arg`, or -1 if absent.\n\n"
                    "Example:\n  \"--port=8080\" -> 6\n  \"--verbose\" -> -1"
                ),
                "reference_solution": (
                    "#include <string.h>\n"
                    "int find_eq(const char *arg) {\n"
                    "    const char *eq = strchr(arg, '=');\n"
                    "    return eq ? (int)(eq - arg) : -1;\n"
                    "}\n"
                ),
                "solution_code": (
                    "#include <stddef.h>\n"
                    "int find_eq(const char *arg) {\n"
                    "    /* TODO */\n"
                    "    (void)arg;\n"
                    "    return -2;\n"
                    "}\n"
                ),
                "test_code": (
                    "#include <assert.h>\n"
                    "extern int find_eq(const char *arg);\n"
                    "int main(void) {\n"
                    "    assert(find_eq(\"--port=8080\") == 6);\n"
                    "    assert(find_eq(\"--verbose\") == -1);\n"
                    "    return 0;\n"
                    "}\n"
                ),
            }
        )
        # BROKEN_ONCE needs one correction, BROKEN_ALWAYS never gets better.
        if "BROKEN_ALWAYS" in text or ("BROKEN_ONCE" in text and "DOJO_REPAIR" not in text):
            reply = reply.replace("return eq ?", "return 7 + eq ?")
        if "ALREADY_SOLVED" in text:
            broken = json.loads(reply)
            broken["solution_code"] = broken["reference_solution"]
            reply = json.dumps(broken)
        if activity:
            stream_exercise(reply)
        else:
            say(reply)
        return

    if "DOJO_ROLE:TEST_AUDIT" in text:
        if "DISPUTE_VALID" in text:
            reply = json.dumps(
                {
                    "verdict": "valid",
                    "explanation": "The instructions explicitly require returning -1 when '=' is missing.",
                }
            )
        else:
            reply = json.dumps(
                {
                    "verdict": "faulty",
                    "original_assertion": 'assert(find_eq("--verbose") == 0);',
                    "corrected_assertion": 'assert(find_eq("--verbose") == -1);',
                    "explanation": "The instructions specify -1 (not 0) when '=' is absent.",
                }
            )
        say(reply)
        return

    if "DOJO_ROLE:MENTOR" in text:
        if "don't understand pointers" in text.lower() or "pointers" in text.lower():
            say(
                "A pointer holds a memory address so a view can refer to part of an existing string without copying.\n"
                "[DOJO_LEARN: pointers]\n"
            )
        else:
            say(
                "Guiding question: what does `strchr` return when the character is not found?"
            )
        return

    if "DOJO_ROLE:DRILL" in text:
        concept = "pointers"
        for line in text.splitlines():
            if line.startswith("CONCEPT:"):
                concept = line.split(":", 1)[1].strip() or concept
        if "FAIL_DRILL" in text:
            say("not valid json")
            return
        reply = json.dumps(
            {
                "status": "drill",
                "title": f"Drill: {concept}",
                "primer": f"A quick primer on {concept}: borrow memory safely without allocation.",
                "lang": "c",
                "recipe": "c-compile-run",
                "solution_file": "solution.c",
                "test_file": "test_solution.c",
                "test_cmd": "cc -Wall -Wextra -g solution.c test_solution.c -o run && ./run",
                "instructions": f"Practice {concept}: return the character at offset 1.",
                "reference_solution": "char second_char(const char *s) { return s[1]; }\n",
                "solution_code": (
                    "char second_char(const char *s) {\n"
                    "    /* TODO */\n"
                    "    (void)s;\n"
                    "    return 0;\n"
                    "}\n"
                ),
                "test_code": (
                    "#include <assert.h>\n"
                    "extern char second_char(const char *s);\n"
                    "int main(void) {\n"
                    "    assert(second_char(\"ab\") == 'b');\n"
                    "    return 0;\n"
                    "}\n"
                ),
            }
        )
        say(reply)
        return

    if "DOJO_ROLE:SENIOR_PEEK" in text:
        say(
            "Takeaways:\n"
            "1. Using pointer arithmetic avoids copying the input buffer.\n"
            "2. Check `eq != NULL` before computing `eq - body` to prevent UB.\n"
        )
        return

    if "DOJO_ROLE:APPLY_POINTERS" in text:
        reply = json.dumps(
            {
                "pointers": [
                    "Look at where src/main.c splits option names from values.",
                    "Verify which buffer owns argv text for the lifetime of the parsed struct.",
                ]
            }
        )
        say(reply)
        return

    say(f"Echo: {text[:80]}")


if __name__ == "__main__":
    prompt = sys.stdin.read()
    if "FAKE_CMD:FAIL" in prompt:
        sys.exit("usage limit reached")
    answer(prompt)
