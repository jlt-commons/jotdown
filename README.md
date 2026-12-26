# jotdown

A lightweight, high-performance Markdown parser for Jolt: all of CommonMark,
GitHub's extensions, and the forms an agent's reply is made of. A port of
[flowdown](https://github.com/localixai/flowdown)'s Rust crate
(`crates/flowdown`), with no dependencies, held to the same test suite.

## Use

```clojure
(require '[jotdown.core :as fd])

(def doc (fd/parse "> [!WARNING] Downtime\n> The migration locks the table.\n"))

(let [callout (first (fd/blocks doc))]
  (fd/kind callout)    ;=> :callout
  (fd/callout callout) ;=> :warning
  (fd/title callout)   ;=> "Downtime"
  (fd/text (first (fd/children (fd/first-child callout)))))
;;=> "The migration locks the table."
```

`parse` reads the text as an agent's reply. `parse-as` takes the dialect:
`:commonmark` (the specification and nothing else), `:github` (with its tables,
strikethrough, task lists, bare links and footnotes) or `:reply` (with the
forms too). `parse-widgets` reads Generative Markdown: components written as
tags, values, blocks of logic and coloured words, with the catalog of component
names you give it.

Any text is a document: nothing throws, and a reply cut mid-stream reads as far
as it goes.

A `Document` is one arena: every node is an index into arrays that hold its
kind, its place in the text and its relatives. A `Node` is a place in it,
wrapped as a value. Walk one with `blocks`, `children`, `first-child`, `next`;
read it with `kind`, `text`, `info`, `dest`, `title`, `name`, `attributes`,
`start`, `aligns`, and the payload accessors `heading-level`, `list-ordered?`,
`list-tight?`, `item-task`, `row-head?`, `cell-align`, `callout`,
`color-mark?`. `prompt` is the section that teaches a model to write the forms.

## Writing

`html` writes a document as the HTML the specifications print their examples
as; `hiccup` keeps the same elements as plain Clojure data — vectors of
`[:tag attrs? children...]`, maps and strings. Elements are never serialized to
markup strings, so a renderer such as Glimmer can draw them directly.

```clojure
(fd/html (fd/parse "# Title\n\n**bold**\n"))
;;=> "<h1>Title</h1>\n<p><strong>bold</strong></p>\n"

(fd/hiccup (fd/parse "# Title\n\n**bold**\n"))
;;=> [[:h1 "Title"] [:p [:strong "bold"]]]
```

`jotdown.hiccup/render` returns the document's top-level nodes as a vector, suited
to a renderer's children (for example `(into [:vbox] (fd/hiccup doc))`), and
`jotdown.html/render` is the same for HTML text. Both go through the shared tree
reading in `jotdown.render`, so node semantics live in one place. Tags and
attributes use ordinary hiccup spelling (`:class`, `:href`, `:disabled true`);
forms and Generative Markdown nodes keep the generic `:form` shape with `:kind`,
not a styled UI. Raw HTML is passed through by `html` and kept as a string by
`hiccup`, where a renderer escapes it as text.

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

The algorithm is flowdown's, kept as close as a Clojure port can: the block
pass reads the text line by line into blocks (`jotdown.blocks`), the inline
pass reads each paragraph's text once, then emphasis and links are settled from
stacks (`jotdown.inline`). The source is a UTF-8 byte array; node text is a
pair of byte offsets into the source or into the one buffer the parser writes
what it had to change into. The scans that run over the bytes (`find`,
`line-end`, `stop`) are native regions (`jotdown.scan`), so they compile to C
in a built binary and to MIR-compiled code under `jolt run`.

The tables — the 2,125 named character references and Unicode's punctuation
ranges — are data in `jotdown.entities` and `jotdown.scan/unicode-punct`,
readable, the same 351 ranges as flowdown's `punct.bin`. The specification
fixtures come from flowdown's `spec/` under `test/resources/jotdown/spec/`
with their licences (CommonMark's CC BY-SA 4.0, cmark-gfm's BSD 2-Clause).

## Tests

```sh
jolt test                      # every namespace under test/
jolt -M:test -n jotdown.core-test   # one namespace
jolt -M:test -v jotdown.core-test/every-example-of-commonmark-reads-as-the-specification-says
```

Every test of the Rust crate is kept as its own namespace: the spec examples
of CommonMark, GFM, the forms and the inlines corpus; the fuzz and linearity
tests; the unit tests of the scanner, entities, tags, refs, notes, formulas,
blocks, math, widgets, prompt and the widget exam. `test/jotdown/render_test.clj`
covers the shared HTML and hiccup output.

## Licence

MIT, as flowdown's crate. See `LICENSE`.
