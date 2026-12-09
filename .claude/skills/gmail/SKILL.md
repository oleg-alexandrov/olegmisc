---
name: gmail
description: >-
  Reading Oleg's email via the claude_ai_Gmail MCP. Carries the key lesson that
  search_threads serves a stale, truncated thread snapshot, so open the thread with
  get_thread and read newest-first. Load when searching or reading Oleg's Gmail, or when a
  recent message cannot be found.
---

# Reading Oleg's Gmail via the MCP

The `mcp__claude_ai_Gmail__*` tools read ONE mailbox: **oleg.alexandrov@gmail.com**.
Do not assume they see everything. The rules below were paid for in a long, painful
session (2026-08-31) where I wrongly concluded a just-delivered email did not exist.

## The #1 bug: search_threads serves a STALE thread snapshot (CRITICAL)

`search_threads` relevance-matches a thread but returns an **old cached copy of its
message list**. In the burn case a live thread of 21 messages (through Aug 31) came
back frozen at its **5-message Aug-8 state** for EVERY query variant. So the search
made it look like "nothing arrived after Aug 8" when in fact the newest message was
from last night. NEVER trust the message array that `search_threads` returns as
current or complete.

Consequences and the rule:
- The moment you have a threadId for a relevant thread, call **`get_thread(threadId)`**
  and sort its `messages[]` by `date` / `internalDate` **DESCENDING**. The NEWEST
  message is the operative one. Read newest-first; do not stop at what search shows.
- By definition we want the newest email in a thread. Sticking to the old
  search-provided messages is the exact failure to avoid.
- Date operators (`newer_than:`, `after:`) are ALSO unreliable here (a 23-day-old
  thread matched `newer_than:6h`). Do not rely on them to bound recency; sort by
  `internalDate` yourself.

## Two mailboxes: gmail vs NASA

Correspondents (e.g. Paul Schenk <schenk@lpi.usra.edu>) write to Oleg's NASA address
**oleg.alexandrov@nasa.gov**, which this MCP CANNOT see. Only messages Oleg forwards
or CCs to gmail appear. A thread titled `Fw: [EXTERNAL] ...` is such a forward. If the
thread exists in gmail at all, `get_thread` it fully (see the stale-snapshot bug) —
its cached search view may hide the very messages you need.

## Debug trick: probe with a word you KNOW is in a recent email

When "I can't find a recent email" happens, do NOT conclude it is missing from a few
keyword searches. Prove whether search can see today's mail at all: query a word you
KNOW appears in some other recent message (Oleg's cue words were `nas` and `rgsw`,
both in that morning's calendar mail). If those surface today's mail but your target
word does not, then either the target truly is not in gmail (it went to NASA), or it
is trapped in a stale-snapshot thread — in which case `get_thread` the thread and read
newest-first. Also probe a correspondent's known misspelling (Paul writes "isisi", not
"isis") — an exact-word hit is the tell that their new mail is or is not indexed.

## get_thread on a big thread is SAVED TO A FILE — use it

A large thread exceeds the tool's token cap; the result is written to a file and the
path is printed in the "error". That file holds the **FULL** thread: every message with
`plaintext_body`. This is often the ONLY way to read the recent messages when search is
stale. Recipe:

    jq -r '.messages[] | "\(.date)  \(.sender) :: \(.subject)"' <file>   # list, then eye the newest
    # then pull recent bodies (strip quoted history / signature blocks):
    python3 - <<'PY'
    import json,re,html
    d=json.load(open("<file>")); 
    for m in d["messages"][-6:]:
        b=html.unescape(m.get("plaintext_body") or m.get("snippet") or "")
        cut=[]; 
        for ln in b.splitlines():
            if re.match(r'^(On .*wrote:|From: |Sent: |-----Original|_{4,}|CAUTION:|Paul Schenk \()', ln.strip()): break
            if ln.strip().startswith('>'): continue
            cut.append(ln)
        print("="*70, m["date"], m["sender"], "\n", "\n".join(cut).strip()[:1500])
    PY

## Accessing Gmail from Antigravity (Gemini)

Antigravity sessions do not have the native `mcp__claude_ai_Gmail__*` tools injected
into their context. When running inside Antigravity and needing to inspect live Gmail:

Invoke headless Claude Code CLI directly via shell execution:

```bash
/Users/oalexan1/.local/bin/claude --dangerously-skip-permissions -p "Search Gmail via the Gmail MCP tool for <criteria>. Follow the instructions in ~/.claude/skills/gmail/SKILL.md."
```

This runs Claude with the Gmail MCP attached, queries the mailbox, and returns the
plain-text message content directly. Do not spend time searching local disk caches
or trying non-existent local tokens.

## Editing a draft Oleg also edits (update_draft replaces the body)

- `update_draft` REPLACES the whole body. Recipients survive if omitted, the text does not. Before
  every update of a draft Oleg may have opened, `get_draft` it and build the new body on top of his
  current text. Never push a body from memory (burned 2026-12-08: his edits were overwritten).
- `get_draft` returns plain text HARD-WRAPPED at about 76 characters. Those breaks are Gmail's
  rendering, not Oleg's. Do not copy them back: rejoin each paragraph into one flowing line before
  `update_draft`, or the sent mail gets real breaks mid-paragraph.
- For a REPLY draft, do NOT put the quoted original (the `>` lines) in the body. Gmail appends the
  quote itself, so including it shows the quote twice. Send only the new text above the quote.
- To check you and Oleg see the same draft, compare a phrase only he added (he may ask you to
  remove a marker word). `list_drafts` with a subject keyword finds the draft id.

## Sending mail to Oleg

For SENDING (not reading), the msmtp path is in the machines-tools skill; this skill is
only about reading via the MCP.

