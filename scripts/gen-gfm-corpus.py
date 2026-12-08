"""Extract the GFM extension examples (table, strikethrough, autolink,
tasklist) from cmark-gfm's spec.txt into spec.json form.

Source (pinned): https://raw.githubusercontent.com/github/cmark-gfm/0.29.0.gfm.13/test/spec.txt

    curl -sfLo /tmp/gfm-spec.txt https://raw.githubusercontent.com/github/cmark-gfm/0.29.0.gfm.13/test/spec.txt
    uv run python scripts/gen-gfm-corpus.py /tmp/gfm-spec.txt > tests/corpus/gfm-0.29.0.gfm.13-extensions.json
"""
import json
import re
import sys

FENCE = "`" * 32
KEEP = {"table", "strikethrough", "autolink", "tasklist"}
out, section, number, state = [], "", 0, None
md, html, ext = [], [], None
for line in open(sys.argv[1], encoding="utf-8").read().split("\n"):
    if state is None:
        m = re.match(r"^#{1,6} +(.*)", line)
        if m:
            section = m.group(1).strip()
        if line.startswith(FENCE + " example"):
            state, md, html = "md", [], []
            ext = line[len(FENCE + " example"):].strip() or None
    elif state == "md":
        if line == ".":
            state = "html"
        else:
            md.append(line)
    elif state == "html":
        if line == FENCE:
            number += 1
            if section.startswith("Task list"):
                ext = "tasklist"  # tagged "disabled" upstream
            if ext in KEEP:
                fix = lambda s: s.replace("→", "\t")
                out.append({"markdown": fix("\n".join(md) + "\n"),
                            "html": fix("\n".join(html) + "\n" if html else ""),
                            "example": number, "section": section,
                            "extension": ext})
            state = None
        else:
            html.append(line)
json.dump(out, sys.stdout, indent=1, ensure_ascii=False)
print()
