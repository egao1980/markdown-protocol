# markdown-protocol

A CommonMark 0.31.2 markdown parser and writer for [cl-stack](https://github.com/egao1980/cl-stack), with the GFM extensions (tables, strikethrough, autolinks, task lists, footnotes). It returns a plain-list AST of blocks and inlines that compares with `EQUAL`, and writes that AST back to Markdown. Link labels match by Unicode case folding and emphasis looks at Unicode punctuation, both through [`unicode-protocol`](https://github.com/egao1980/unicode-protocol) with the best backend for the Lisp (0.6.0), so every Lisp gives the same result.

Brief: [`cl-stack/docs/capabilities/markdown.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/markdown.md).

| Consumer | Use |
|----------|-----|
| [`tui-markdown`](https://github.com/egao1980/tui-markdown) | renders the AST as styled terminal lines (re-exports `parse-markdown`) |
| [`html-markdown`](https://github.com/egao1980/html-markdown) | renders the AST as html-protocol nodes (cl-blog) |
| [`doc-extract-protocol`](https://github.com/egao1980/doc-extract-protocol) | `parse-markup` maps the AST onto the extracted-document model |

```lisp
(asdf:load-system "markdown-protocol")

(stack-markdown:parse-markdown "# Hi
Some *emphasis* and [a link](https://example.com).")
;; → ((:heading 1 ("Hi"))
;;    (:paragraph ("Some " (:emph ("emphasis")) " and "
;;                 (:link "https://example.com" ("a link")) ".")))

(stack-markdown:parse-markdown "- [x] done[^1]

[^1]: See www.example.com."
  :extensions stack-markdown:+gfm-extensions+)
;; → ((:bullet-list t (((:paragraph ((:checkbox t) "done" (:footnote-ref "1" 1))))))
;;    (:footnotes (("1" 1 ((:paragraph ("See " (:link "http://www.example.com"
;;                                                ("www.example.com")) ".")))))))

(stack-markdown:write-markdown '((:heading 2 ("A")) (:paragraph ("1. not a list"))))
;; → "## A

1\\. not a list
"
```

## API

| Function | Result |
|----------|--------|
| `(parse-markdown string &key html titles extensions code-metadata max-nesting)` | list of blocks |
| `(parse-markdown-document string &key …)` | `(values blocks open-fence)`: OPEN-FENCE is `(char . length)` when a top-level fenced code block runs unclosed to the end, for streaming readers |
| `(write-markdown blocks &optional stream &key preserve-code-style)` | Markdown text that parses back to BLOCKS (with the same options); a string, or written to STREAM |

| Option | Default | Effect |
|--------|---------|--------|
| `:html` | `nil` | `t`: raw HTML becomes `(:html-block string)` / `(:html string)`; `nil`: HTML is not recognised and stays text (markdown-it's `html: false`) |
| `:titles` | `nil` | `t`: `(:link url inlines title)` / `(:image url alt title)` when a title is given; `nil`: titles are dropped |
| `:extensions` | `(:table :strikethrough)` | any of `+gfm-extensions+` = `(:table :strikethrough :autolink :task-list :footnote)`; `()` = plain CommonMark |
| `:max-nesting` | `*markdown-max-nesting*` = 100 | deepest block containers, and deepest emphasis / links inside one block; deeper ones stay source text (0.5.0) |

The defaults keep the node shapes of 0.2.0, so existing consumers need no change; new node kinds appear only when asked for. A non-string signals `type-error`. Any string parses, in time linear in its length, into an AST no deeper than the nesting cap, so a recursive walk over it is safe (0.5.0). Link labels hold at most 999 characters and destinations at most 32 nested parentheses, as in cmark.

## AST

```text
Blocks:  (:paragraph inlines)  (:heading level inlines)  (:thematic-break)
         (:code-block language lines &rest metadata) ; language: first info word or NIL
         (:html-block string)                        ; :html t
         (:block-quote blocks)
         (:bullet-list tight items)                  ; items: list of block lists
         (:ordered-list start delimiter tight items) ; delimiter #\. or #\)
         (:table alignments header rows)             ; :left :right :center NIL;
                                                     ; a cell is a list of inlines
         (:footnotes ((label n blocks) …))           ; last block; :footnote
Inlines: string  (:emph inlines)  (:strong inlines)  (:strike inlines)
         (:code string)  (:link url inlines [title])  (:image url alt-inlines [title])
         (:html string)                              ; :html t
         (:soft-break)  (:hard-break)
         (:checkbox checked)                         ; first inline of a task item; :task-list
         (:footnote-ref label n)                     ; n = 1-based order of first reference
```

Adjacent strings are merged and empty strings are dropped. Entities are decoded; URLs are kept as written (escapes and entities resolved, not percent-encoded).

## Conformance

| Corpus | Result |
|--------|--------|
| [CommonMark 0.31.2 spec.json](https://spec.commonmark.org/0.31.2/spec.json) | 652 / 652 |
| [cmark-gfm 0.29.0.gfm.13](https://github.com/github/cmark-gfm/blob/0.29.0.gfm.13/test/spec.txt) extension examples (tables, strikethrough, autolinks, task lists) | 23 / 23 |
| markdown-it-py 4.3.0 + mdit-py-plugins 0.7.0 on GFM extras | 34 / 38; the 4 differences follow GFM (listed in `tests/spec-test.lisp`) |
| Writer round trip `parse ∘ write ∘ parse = parse` over all three | 100% |

The corpora live in `tests/corpus/`, with their generators in `scripts/`. The tests render the AST to the reference HTML shape and compare strings.

Streaming: with setext headings, lazy continuation lines and reference definitions, a later line can change the last open block, and a late reference definition can turn earlier `[text]` into a link.

## Tests

```sh
cl-repo test --system markdown-protocol
```

## License

MIT. See [LICENSE](LICENSE).

### Code block round trips

Pass `:code-metadata t` to either parser to retain the complete decoded fence
info string and the source style. A fenced node carries `:style :fenced :info string`,
and an indented node carries `:style :indented`. The default parser returns the
three-element code block used by existing renderers.

`write-markdown` uses the recorded style. To emit fences for all code blocks
while keeping their info strings, call
`(write-markdown blocks nil :preserve-code-style nil)`.
