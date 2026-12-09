---
name: google-workspace
description: >-
  Google Workspace REST API automation with Oleg's own OAuth credentials and local Python tools - ADDING, LISTING, or REPLYING TO COMMENTS in a Google Doc (e.g. a status comment in David's doc B, which the Google Docs MCP connector cannot do), creating a Doc in his Drive, plus the plan for Gmail drafts and Docs editing. Load whenever asked to add a comment to, comment on, flag as done in, read comments of, or reply in a Google Doc (new comments go through the Chrome browser tools), or when setting up or refreshing credentials.json / token.json.
---

# Google Workspace Automation Runbook and Plan

This skill records the plan and setup instructions for enabling programmatic access to Gmail drafts, Google Docs, and Google Drive for the assistant.

## Motivation and Goal

- **Gmail drafts**: Create and modify draft emails directly in Gmail via the Gmail API, eliminating manual copy-pasting of drafted messages.
- **Google Docs**: Read and inspect document structure, append content, or make automated edits to Google Docs (*.gdoc*) via the Google Docs API.
- **Google Drive**: Complement existing *rclone* workflows with direct REST API operations for file management and sharing.

## Prerequisites and Cost

- **Cost**: Completely free. Google Cloud Platform personal projects and Google Workspace API quotas for personal use incur no charge.
- **Tools**: Python with *google-auth-oauthlib* and *google-api-python-client*.

## Implementation Plan

### Step 1: Google Cloud Console Configuration

Perform this one-time setup in the web browser at *console.cloud.google.com*:
1. Create a project named *Local Agent* or *Workspace Tools*.
2. Navigate to *APIs & Services > Library* and enable:
  - *Gmail API*
  - *Google Docs API*
  - *Google Drive API*
3. Configure the OAuth Consent Screen (*APIs & Services > OAuth consent screen*):
  - User Type: *External*.
  - Fill in application name and user support email.
  - In *Test users*, add the user's Google account email.
4. Create Credentials (*APIs & Services > Credentials > Create Credentials > OAuth client ID*):
  - Application type: *Desktop app*.
  - Name: *Local Desktop Client*.
  - Download the resulting JSON file and save it locally as *~/.config/google-workspace/credentials.json*.

### Step 2: Local Environment Setup

Install required Google client libraries:
```bash
pip install --upgrade google-api-python-client google-auth-httplib2 google-auth-oauthlib
```

### Step 3: Authorization Flow (Token Generation)

A Python script will run locally to prompt authorization:
- Scopes to request:
  - *https://www.googleapis.com/auth/gmail.compose* (allows draft creation and sending without full mailbox access)
  - *https://www.googleapis.com/auth/documents* (allows reading and writing Google Docs)
  - *https://www.googleapis.com/auth/drive.file* (access to files created or opened by the app)
- The script launches a local web server, opens the browser consent prompt, and saves *~/.config/google-workspace/token.json*.
- Like *rclone authorize*, this requires clicking through the unverified app warning once.

### Step 4: Python Helper Scripts and Tooling

Create helper scripts under *~/.claude/skills/google-workspace/scripts/* (or in a dedicated tools path):
- *gmail_draft.py*: Takes subject, recipient, and markdown or plain text body, creates an RFC 2822 MIME message, and calls the drafts create endpoint.
- *gdoc_tool.py*:
  - *read*: Extracts clean plain text or markdown from a Google Doc using its document ID.
  - *append*: Inserts text at the end of a document via *batchUpdate* (*InsertTextRequest*).
  - *replace*: Replaces text patterns within a document.

## Technical Caveats

- **Google Docs API structural complexity**: Unlike local text files, Google Docs are tree-structured objects. Editing arbitrary paragraphs requires calculating exact UTF-16 character indices. Appending to the end of a document is straightforward; inline editing requires caution with index offsets.
- **Gmail draft creation**: The Gmail API requires base64url-encoded RFC 2822 MIME messages. Proper handling of UTF-8 encoding in headers and body text is required.
- **Token security**: Never commit *credentials.json* or *token.json* to any git repository. Store them under *~/.config/google-workspace/* with permissions set to *0600*.

## ADD A COMMENT TO A DOC - default procedure (read this first)

When Oleg says "add a comment to doc X on item Y" (e.g. "flag A3 as done in doc B"):
1. Draft the text in chat (house prose rules, @mentions of who should know), get his go.
2. Thread already on that line? (*gdoc_comment.py list*) -> *reply* to it via the API.
3. Otherwise post a NEW comment in the browser: claude-in-chrome tools (session started
   with *ce*), recipe in the BROWSER bullet below. Ask first if a share dialog would add
   someone new to the doc.
4. Verify with *list*. Mention emails arrive as a Google digest ~15-20 min later.
5. Log it in the project notes (e.g. the KH-9 round status row).
Usual addresses: Oleg oleg.alexandrov@nasa.gov and oleg.alexandrov@gmail.com, Scott
scott.t.mcmichael@nasa.gov, David dshean@uw.edu. Doc B id in MEMORY.md (DSI block).

## Doc comments (the working tool)

The Google Docs MCP connector can read comments (*read_doc* with *commentsIncluded*) and
edit body text (also as a suggestion), but it CANNOT create or reply to comments. For that
use the local tool, which calls the Drive v3 comments API as Oleg's gmail account:

```bash
T=~/.claude/skills/google-workspace/scripts/gdoc_comment.py
$T auth                                   # one-time browser consent, caches token.json
$T create-doc "Comment test"              # prints doc id + URL
$T add <doc_id> "text" --anchor kix.xxx   # new comment, VISIBLE only with an existing anchor
$T list <doc_id>                          # id, time, author, open/resolved, replies
$T reply <doc_id> <comment_id> "text"
```

- The doc id is the long string in the URL after */d/*.
- Env: conda *gworkspace* (the script's shebang points at it).
- Scopes: full *drive* (needed to comment on docs the app did not create) plus *documents*.
- Setup (done once, 2026-12-08): existing GCP project GeminAmesStereoPipeline (gmail), Drive
  and Docs APIs on, External consent screen in testing mode with the gmail as test user,
  Desktop OAuth client saved as *~/.config/google-workspace/credentials.json* (0600).
- TESTED 2026-12-08 on a scratch doc ("Comment test" in Oleg's Drive):
  - REPLY to an existing comment (one made in the browser): WORKS, shows in the thread.
  - NEW comment REUSING the kix anchor of an existing (browser-made) comment: WORKS, shows
    highlighted on that comment's text ("Third test"). Get anchors from *list* fields.
  - NEW comment with no anchor, quote only, or a kix id from a Docs named range: stored
    (list shows it) but NEVER displayed in the Docs page. Known Google limit.
  - *+email* becomes a real @-mention chip AND does notify, same as a browser mention.
    Google BATCHES the emails, about 15-20 min late, one "New activity" digest per doc
    (the NASA inbox got one at ~17:40 listing every API comment and reply, even the
    comment hidden in the page). Do not judge "no email" before ~20 min.
    A second, separate account (andy.x.andersen) shared on the doc also got the digest
    with the API reply that mentioned it, so API mentions reach other people. Its digest
    left out the hidden comment, so hidden comments are useless for anyone new.
  - Workflow for doc B: reply into an existing thread, or new comment on an existing
    anchor, with +email mentions for whoever should be notified. Or put a
    status line in the body as a tracked suggestion (Docs MCP *update_doc*, writeMode SUGGEST).
- NEW comment on fresh text: use the BROWSER (claude-in-chrome skill, Chrome extension,
  session started with *ce*, which passes --chrome via ~/bin/ce.exp). TESTED 2026-12-08
  on "Comment test 2": open the doc in an MCP tab, triple-click the line to select it, key cmd+alt+m, type the text with
  @email, click the person in the mention picker, click Comment. A mention of someone
  without access pops "Someone needs access": "Share with people" as Commenter, then
  Comment. Result is a normal anchored comment (API list shows a kix anchor). Verify
  with *list* afterwards. For doc B, ask before any share dialog that adds a new person.
- EDIT an existing comment (one Oleg's account wrote, even in the browser): Drive v3
  *comments().update(fileId, commentId, body={"content": text}, fields=...)* WORKS
  (2026-12-08, rejoined stray line breaks in the doc B A1 comment). The comment id is
  the FULL id as *list* prints it, *doco.* prefix included (without it: 404). Write a
  mention as *+email* in the new content, and the mailto chip survives.
  Browser-pasted comments can carry hard newlines from a terminal copy, check *content*.
- Comment text follows the house prose rules (no semicolons, no dash connectors). Draft it
  in chat and post only when Oleg says to post: a comment in a shared doc is outward-facing.
