#!/usr/bin/env python3
# Compare two raw (not conda-unpacked) env trees file by file. Files that differ
# only because of an embedded prefix or placeholder are reported separately.
import hashlib
import os
import sys
from collections import Counter

old, new = sys.argv[1], sys.argv[2]
prefix_marks = [b'/Users/oalexan1/', b'_placehold', b'/Users/runner/']

def files(root):
  out = {}
  for r, d, fs in os.walk(root):
    for f in fs:
      p = os.path.join(r, f)
      rel = os.path.relpath(p, root)
      if os.path.islink(p):
        out[rel] = ('link', os.readlink(p))
      else:
        out[rel] = ('file', p)
  return out

def md5(p):
  return hashlib.md5(open(p, 'rb').read()).hexdigest()

def has_prefix(p):
  data = open(p, 'rb').read()
  return any(m in data for m in prefix_marks)

a, b = files(old), files(new)
real, prefix_only, links = [], 0, []
for rel in sorted(set(a) & set(b)):
  if rel.startswith('conda-meta/') or '__pycache__' in rel or rel.startswith('bin/conda-unpack'):
    continue
  ta, tb = a[rel], b[rel]
  if ta[0] == 'link' or tb[0] == 'link':
    if ta != tb:
      links.append((rel, ta, tb))
    continue
  if md5(ta[1]) == md5(tb[1]):
    continue
  if has_prefix(ta[1]) or has_prefix(tb[1]):
    prefix_only += 1
  else:
    real.append(rel)
print('only_old', len(set(a) - set(b)), 'only_new', len(set(b) - set(a)))
print('differ_by_prefix_only', prefix_only)
print('link_diffs', len(links))
for l in links[:20]:
  print('  LINK', l)
print('real_content_diffs', len(real))
c = Counter(r.split('/')[0] + '/' + (r.split('/')[1] if '/' in r else '') for r in real)
for k, v in c.most_common(30):
  print('  ', v, k)
for r in real[:60]:
  print('  DIFF', r)
