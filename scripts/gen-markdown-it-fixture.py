"""Freeze markdown-it-py's HTML for GFM-extra inputs (second reference).

markdown-it-py "gfm-like" preset (tables, strikethrough, linkify) plus
mdit-py-plugins footnote and tasklists.

    uv run --with markdown-it-py==4.3.0 --with mdit-py-plugins==0.7.0 \
      --with linkify-it-py==2.2.0 python scripts/gen-markdown-it-fixture.py \
      > tests/corpus/markdown-it-gfm.json
"""
import json
import sys

import markdown_it
import mdit_py_plugins
from markdown_it import MarkdownIt
from mdit_py_plugins.footnote import footnote_plugin
from mdit_py_plugins.tasklists import tasklists_plugin

CASES = {
    "Footnotes": [
        "Text[^1].\n\n[^1]: One.\n",
        "A[^a] b[^b].\n\n[^b]: Bee.\n[^a]: Ay.\n",
        "Twice[^x] and again[^x].\n\n[^x]: Note.\n",
        "Long[^l].\n\n[^l]: First para.\n\n    Second para.\n",
        "Lazy[^z].\n\n[^z]: one\ntwo\n",
        "Unused.\n\n[^u]: Never cited.\n",
        "Missing[^nope].\n",
        "Case[^Note].\n\n[^note]: folded.\n",
        "List[^c].\n\n[^c]: - x\n    - y\n",
        "In *emph[^e]*.\n\n[^e]: E.\n",
        "Nested[^n].\n\n[^n]: See[^m].\n[^m]: M.\n",
        "[^q]: Defined first.\n\nThen used[^q].\n",
    ],
    "Task lists": [
        "- [ ] a\n- [x] b\n",
        "- [X] upper\n",
        "* [ ] star\n",
        "1. [x] ordered\n2. [ ] two\n",
        "- [x] a\n  - [ ] b\n",
        "- [ ] a\n\n- [x] b\n",
        "- [ ]no space\n",
        "- [y] other\n",
        "- [ ] *emph* text\n",
        "- plain\n- [ ] mixed\n",
        "[ ] not in a list\n",
    ],
    "Autolinks": [
        "see www.commonmark.org here\n",
        "https://example.com/path?q=1 ok\n",
        "(http://a.example.com/x)\n",
        "mail foo@bar.baz now\n",
        "end www.example.com.\n",
        "`www.code.org` stays\n",
        "[www.inlink.org](http://x)\n",
        "*www.emph.org*\n",
        "http://a.b/c_(d)\n",
    ],
    "Tables": [
        "| a | b |\n| --- | :-: |\n| 1 | 2 |\n",
        "a | b\n--|--\n1 | 2 | 3\n",
        "| x |\n|---|\n| `y \\| z` |\n",
    ],
    "Strikethrough": [
        "~~gone~~ text\n",
        "~one~ tilde\n",
        "x ~~~three~~~\n",
    ],
}

md = MarkdownIt("gfm-like").use(footnote_plugin).use(tasklists_plugin)
out = []
n = 0
for section, inputs in CASES.items():
    for text in inputs:
        n += 1
        out.append({"markdown": text, "html": md.render(text), "example": n, "section": section})
json.dump({"generator": "markdown-it-py %s, mdit-py-plugins %s" % (markdown_it.__version__, mdit_py_plugins.__version__),
           "examples": out}, sys.stdout, indent=1, ensure_ascii=False)
print()
