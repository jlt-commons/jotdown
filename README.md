# jotdown

A dependency-free Markdown parser for Jolt: CommonMark, GitHub's extensions, and
the forms an agent's reply is made of. It is a port of
[flowdown](https://github.com/localixai/flowdown)'s Rust crate
(`crates/flowdown`) and keeps the same test suite.

## Use

```clojure
(require '[jotdown.core :as jd])

(def doc (jd/parse "> [!WARNING] Downtime\n> The migration locks the table.\n"))

(let [callout (first (jd/blocks doc))]
  (jd/kind callout)    ;=> :callout
  (jd/callout callout) ;=> :warning
  (jd/title callout)   ;=> "Downtime"
  (jd/text (first (jd/children (jd/first-child callout)))))
;;=> "The migration locks the table."
```

`parse` reads the text as an agent's reply. `parse-as` chooses the dialect:
`:commonmark` (the specification and nothing else), `:github` (with its tables,
strikethrough, task lists, bare links and footnotes), or `:reply` (with the
forms too). `parse-widgets` reads Generative Markdown: components written as
tags, values, blocks of logic and coloured words, using the catalog of component
names you pass it.

Any text is a document: nothing throws, and a reply cut mid-stream reads as far
as it goes.

A `Document` is one arena: every node is an index into arrays holding its kind,
its place in the text, and its relatives. A `Node` wraps a place in it. Walk one
with `blocks`, `children`, `first-child`, `next`; read it with `kind`, `text`,
`info`, `dest`, `title`, `name`, `attributes`, `start`, `aligns`, and the payload
accessors `heading-level`, `list-ordered?`, `list-tight?`, `item-task`,
`row-head?`, `cell-align`, `callout`, `color-mark?`. The prompt text that
teaches a model to write the forms is left to the caller; the library only reads
those forms.

## Writing

`html` turns a document into the HTML the specifications show for their
examples. `hiccup` builds the same elements as plain Clojure data: vectors of
`[:tag attrs? children...]`, maps, and strings. Elements are never serialized to
markup strings, so a renderer such as Glimmer can draw them directly.

```clojure
(jd/html (jd/parse "# Title\n\n**bold**\n"))
;;=> "<h1>Title</h1>\n<p><strong>bold</strong></p>\n"

(jd/hiccup (jd/parse "# Title\n\n**bold**\n"))
;;=> [[:h1 "Title"] [:p [:strong "bold"]]]
```

`jotdown.hiccup/render` returns the document's top-level nodes as a vector, ready
to use as a renderer's children (for example `(into [:vbox] (jd/hiccup doc))`).
`jotdown.html/render` does the same for HTML text. Both share the tree reading
in `jotdown.render`, so node semantics live in one place. Tags and attributes
use ordinary hiccup spelling (`:class`, `:href`, `:disabled true`); forms and
Generative Markdown nodes keep a generic `:form` shape with `:kind` rather than
styled UI elements. `html` passes raw HTML through as written; `hiccup` keeps it
as a string, which a renderer escapes as text.

## What it reads

- **CommonMark 0.31.2**: every one of the specification's 652 examples
  (`test/jotdown/core_test.clj`).
- **GitHub's extensions**: tables, strikethrough, task lists, bare links,
  footnotes.
- **The forms of a reply**: a quote whose first line is a marker is a callout
  (`[!NOTE]`, `[!TIP]`, `[!IMPORTANT]`, `[!WARNING]`, `[!CAUTION]`), steps
  (`[!STEPS]`), tabs (`[!TABS]`), figures (`[!STATS]`), the case for and
  against (`[!PROS]`, `[!CONS]`), a folded section (`[!DETAILS]`) or sources
  (`[!SOURCES]`).
- **Formulas**, in a reply: `$x$`, `$$x$$`, `\(x\)`, a `$$` fence, a `math`
  fence or `\[ … \]`.
- **Generative Markdown** (`parse-widgets`): components, `{expression}`,
  `{#each …}`, `{#if …}`, `[words]{.blue}`.

## How it is made

The algorithm follows flowdown as closely as a Clojure port can. The block pass
reads the text line by line into blocks (`jotdown.blocks`). The inline pass
reads each paragraph's text once, then settles emphasis and links from stacks
(`jotdown.inline`). The source is a UTF-8 byte array; node text is a pair of
byte offsets, either into the source or into the single buffer the parser uses
for text it had to change. The byte scans (`find`, `line-end`, `stop`) are
native regions (`jotdown.scan`), so they compile to C in a built binary and to
MIR-compiled code under `jolt run`.

The 2,125 named character references live in `jotdown.entities`, and Unicode's
punctuation ranges in `jotdown.scan/unicode-punct`, both as readable data; the
ranges are the same 351 ranges as flowdown's `punct.bin`. The specification
fixtures come from flowdown's `spec/` under `test/resources/jotdown/spec/`
with their licences (CommonMark's CC BY-SA 4.0, cmark-gfm's BSD 2-Clause).

## Tests

```sh
jolt test                      # every namespace under test/
jolt -M:test -n jotdown.core-test   # one namespace
jolt -M:test -v jotdown.core-test/every-example-of-commonmark-reads-as-the-specification-says
```

Each test of the Rust crate lives in its own namespace: the spec examples of
CommonMark, GFM, the forms and the inlines corpus; the fuzz and linearity tests;
the unit tests of the scanner, entities, tags, refs, notes, formulas, blocks,
math, widgets, prompt and the widget exam. `test/jotdown/render_test.clj` covers
the shared HTML and hiccup output.

## Licence

MIT, as flowdown's crate. See `LICENSE`.
