#!/Users/oalexan1/miniconda3/envs/gworkspace/bin/python
"""Create Google Docs and add, list, or reply to their comments via the Drive v3 API.

Usage:
  gdoc_comment.py auth
  gdoc_comment.py create-doc "<title>"            -> prints doc id and URL
  gdoc_comment.py add <doc_id> "<text>" [--quote "<text in doc>"]
  gdoc_comment.py list <doc_id>
  gdoc_comment.py reply <doc_id> <comment_id> "<text>"

Credentials: ~/.config/google-workspace/credentials.json (Desktop OAuth client).
Token cached in ~/.config/google-workspace/token.json.
"""

import argparse
import os
import sys

from google.auth.transport.requests import Request
from google.oauth2.credentials import Credentials
from google_auth_oauthlib.flow import InstalledAppFlow
from googleapiclient.discovery import build

CONF_DIR = os.path.expanduser("~/.config/google-workspace")
CRED_FILE = os.path.join(CONF_DIR, "credentials.json")
TOKEN_FILE = os.path.join(CONF_DIR, "token.json")
# Full drive scope is needed to comment on docs this app did not create (e.g. doc B).
SCOPES = ["https://www.googleapis.com/auth/drive",
          "https://www.googleapis.com/auth/documents"]


def get_creds():
  creds = None
  if os.path.exists(TOKEN_FILE):
    creds = Credentials.from_authorized_user_file(TOKEN_FILE, SCOPES)
  if creds and creds.valid:
    return creds
  if creds and creds.expired and creds.refresh_token:
    creds.refresh(Request())
  else:
    if not os.path.exists(CRED_FILE):
      sys.exit("Missing " + CRED_FILE)
    flow = InstalledAppFlow.from_client_secrets_file(CRED_FILE, SCOPES)
    creds = flow.run_local_server(port=0)
  with open(TOKEN_FILE, "w") as f:
    f.write(creds.to_json())
  os.chmod(TOKEN_FILE, 0o600)
  return creds


def drive_service():
  return build("drive", "v3", credentials=get_creds())


def main():
  p = argparse.ArgumentParser()
  sub = p.add_subparsers(dest="cmd", required=True)
  sub.add_parser("auth")
  c = sub.add_parser("create-doc")
  c.add_argument("title")
  a = sub.add_parser("add")
  a.add_argument("doc_id")
  a.add_argument("text")
  a.add_argument("--quote", default=None)
  a.add_argument("--anchor", default=None,
                 help="kix anchor of an existing comment (from list), else the comment is hidden")
  l = sub.add_parser("list")
  l.add_argument("doc_id")
  r = sub.add_parser("reply")
  r.add_argument("doc_id")
  r.add_argument("comment_id")
  r.add_argument("text")
  args = p.parse_args()

  if args.cmd == "auth":
    get_creds()
    print("Token OK:", TOKEN_FILE)
    return

  drive = drive_service()
  if args.cmd == "create-doc":
    f = drive.files().create(
      body={"name": args.title, "mimeType": "application/vnd.google-apps.document"},
      fields="id,webViewLink").execute()
    print(f["id"], f["webViewLink"])
  elif args.cmd == "add":
    body = {"content": args.text}
    # A quote is shown in the comment, but the API cannot anchor it to the text.
    if args.quote:
      body["quotedFileContent"] = {"mimeType": "text/plain", "value": args.quote}
    if args.anchor:
      body["anchor"] = args.anchor
    cm = drive.comments().create(fileId=args.doc_id, body=body,
                                 fields="id,content,author(displayName)").execute()
    print(cm["id"], cm["author"]["displayName"], cm["content"])
  elif args.cmd == "list":
    res = drive.comments().list(
      fileId=args.doc_id, includeDeleted=False,
      fields="comments(id,anchor,quotedFileContent,author(displayName),content,resolved,createdTime,"
             "replies(author(displayName),content))").execute()
    for cm in res.get("comments", []):
      print(cm["id"], cm["createdTime"], cm["author"]["displayName"],
            "resolved" if cm.get("resolved") else "open",
            "anchor=" + cm.get("anchor", "none"),
            "on=" + repr(cm.get("quotedFileContent", {}).get("value", "")),
            "|", cm["content"])
      for rp in cm.get("replies", []):
        print("   reply:", rp["author"]["displayName"], "|", rp["content"])
  elif args.cmd == "reply":
    rp = drive.replies().create(fileId=args.doc_id, commentId=args.comment_id,
                                body={"content": args.text},
                                fields="id,content").execute()
    print(rp["id"], rp["content"])


if __name__ == "__main__":
  main()
