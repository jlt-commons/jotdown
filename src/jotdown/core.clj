(ns jotdown.core
  "Markdown as a language model writes it, read into a tree: the blocks line by
  line (`jotdown.blocks`), then each paragraph's text (`jotdown.inline`), every
  node in one arena (`jotdown.tree`), a reply's forms by their markers
  (`jotdown.forms`), and the components of Generative Markdown
  (`jotdown.widgets`). More text is read into a document with `parse*` and
  `empty-doc`/`empty-stream`. A document is written out as HTML text (`html`,
  `->html`) or as hiccup data (`hiccup`, `->hiccup`), the latter through the
  customisable renderer map in `jotdown.transform`.

  ```clojure
  (require '[jotdown.core :as fd])
  (let [doc (fd/parse \"> [!WARNING] Downtime\\n> The table locks.\\n\")]
        callout (first (fd/blocks doc))]
    (fd/kind callout)   ;=> :callout
    (fd/callout callout);=> :warning
    (fd/title callout)) ;=> \"Downtime\"
  ```"
  (:refer-clojure :exclude [name next])
  (:require
   [jotdown.blocks :as blocks]
   [jotdown.hiccup :as hiccup-render]
   [jotdown.html :as html-render]
   [jotdown.inline :as inline]
   [jotdown.transform :as transform]
   [jotdown.tree :as tree]
   [jotdown.widgets :as widgets]))

(defn- dialect-reads
  [dialect]
  (case dialect
    :commonmark {:gfm false :forms false :math false :widgets nil}
    :github {:gfm true :forms false :math false :widgets nil}
    :reply {:gfm true :forms true :math true :widgets nil}))

(defn- config-for
  "What a reader is configured with, from an options map: `:dialect`,
  `:widgets`, `:disable-inline-formulas`, and for `parse*` how chunks join
  (`:stream true` continues the same text; `:separator` sets the text put
  between chunks, a blank line by default)."
  [opts]
  (let [opts (or opts {})
        opts (merge (when (map? (:opts opts)) (:opts opts))
                    (dissoc opts :opts))
        dialect (or (:dialect opts) :reply)
        base (dialect-reads dialect)
        math (and (:math base) (not (:disable-inline-formulas opts)))
        footnotes (not (:disable-footnotes opts))
        separator (cond
                    (contains? opts :separator) (or (:separator opts) "")
                    (:stream opts) ""
                    (:fragments opts) "\n\n"
                    :else "\n\n")]
    (assoc base
           :dialect dialect
           :widgets (:widgets opts)
           :math math
           :footnotes footnotes
           :separator separator)))

(defn- read-document
  "`text` read with the reader configuration `config`."
  [^String text config]
  (let [^jotdown.tree.Document doc
        (if (:widgets config)
          (let [sub (widgets/parse-widgets text (:widgets config))]
            (.set-config sub config)
            sub)
          (let [doc (tree/document text config)
                ^jotdown.blocks.Blocks b (blocks/read doc config)]
            (inline/read doc (.definitions b) (.footnotes b) config)))]
    doc))

(defn parse-as
  "`text` read as `dialect` has it: `:commonmark` (the specification and nothing
  else), `:github` (with its tables, strikethrough, task lists, bare links and
  footnotes) or `:reply` (with the forms too). Any text is a document: nothing
  fails, and a reply cut mid-stream reads as far as it goes."
  [^String text dialect]
  (read-document text (config-for {:dialect dialect})))

(defn parse
  "`text` read as an agent's reply. With `opts`: `:dialect` chooses the dialect
  (`:commonmark`, `:github` or `:reply`), `:widgets` a component catalog,
  `:disable-inline-formulas` turns off `$`-delimited formulas, and
  `:disable-footnotes` turns off footnotes."
  ([text]
   (parse-as text :reply))
  ([opts text]
   (read-document text (config-for opts))))

(defn parse-widgets
  "`text` read as an agent's reply (as `parse` reads it), with the components
  `widgets` names (`{:blocks [...] :inlines [...] :colors true}`), blocks of
  logic, values and, when asked, coloured words. Any text is a document."
  [text widgets]
  (read-document text (config-for {:widgets widgets})))

;; ---- Incremental reading -----------------------------------------------------

(def empty-doc
  "An empty document to start `parse*` from. Each text passed to `parse*` is a
  markdown fragment of its own: a blank line is put between fragments. Use
  `empty-stream` for chunks of one continuous text."
  (read-document "" (config-for {:fragments true})))

(def empty-stream
  "An empty document to start `parse*` from where each text continues the same
  markdown, byte for byte: a construct may span chunks. Reading all chunks
  gives the same document as reading their concatenation at once."
  (read-document "" (config-for {:stream true})))

(defn parse*
  "Read `text` into `ctx` and return the document so far. `ctx` is a document
  (from `empty-doc`, `empty-stream`, `parse` or `parse-as`) or an options map
  as for `parse`. With `empty-doc` each call adds a markdown fragment, so

    (-> empty-doc (parse* \"# Title\") (parse* \"## Section\"))

  has two headings; with `empty-stream` chunks continue one text, so partial
  constructs close across calls. `:separator` sets the text between fragments
  (a blank line by default) and `:stream true` makes chunks continuous.

  Supports the same options as `parse` via `{:opts {...}}` in a map `ctx`."
  ([text]
   (parse* empty-doc text))
  ([ctx text]
   (let [^jotdown.tree.Document doc
         (cond
           (instance? jotdown.tree.Document ctx) ctx
           (map? ctx) (read-document "" (config-for ctx))
           :else (throw (IllegalArgumentException.
                         "parse* takes a document or an options map")))
         config (or (.config doc) (config-for {}))
         source (.source doc)
         separator (if (pos? (.length ^String source))
                     (let [s (:separator config)]
                       (if (string? s) s ""))
                     "")
         text (if (string? text) text (str text))]
     (read-document (str source separator text) config))))

;; ---- Writing a document -------------------------------------------------------

(defn html
  "The document as HTML text, in the form the CommonMark and GFM specifications
  print. Raw HTML in the source is passed through as written."
  [doc]
  (html-render/render doc))

(defn hiccup
  "The document as hiccup data: regular Clojure vectors, maps and strings, never
  HTML text. Returns a vector of the document's top-level nodes, suited to a
  renderer such as Glimmer. Raw HTML is kept as a string, which a renderer
  escapes as text."
  [doc]
  (hiccup-render/render doc))

(def default-hiccup-renderers
  "The default map of node kind to Hiccup renderer, for `->hiccup`."
  transform/default-hiccup-renderers)

(defn- as-node
  [markdown]
  (cond
    (string? markdown) (tree/root (parse markdown))
    (instance? jotdown.tree.Document markdown) (tree/root markdown)
    :else markdown))

(defn transform
  "Transform a markdown string, a Document, or a Node by rendering each node
  with a map of node kind to renderer, returning whatever the renderer for the
  root returns. `->hiccup` is this with Hiccup renderers; use this to target
  other things."
  ([renderers markdown]
   (transform/->hiccup renderers (as-node markdown))))

(defn ->hiccup
  "Turns a markdown string, a Document, or a Node into Hiccup data. Optionally
  takes a map of node kind to renderer first, usually
  `default-hiccup-renderers` with some kinds replaced. A renderer is called
  `(f ctx node)` where `ctx` carries `:renderers`, `:parent` and `:default` (a
  function of `(ctx node)` that renders a node with its default renderer); use
  `into-hiccup` to render a node's children with the same map."
  ([markdown]
   (->hiccup default-hiccup-renderers markdown))
  ([renderers markdown]
   (transform renderers markdown)))

(defn into-hiccup
  "Helper for a custom Hiccup renderer: takes a Hiccup vector, a context and a
  node, and embeds the node's children into the vector, rendered through the
  context's renderers. The node itself is not embedded, only its children (or
  its text, for a leaf such as a formula)."
  [markup ctx node]
  (transform/into-markup markup ctx node))

(defn node->text
  "The text of a node, with no formatting: its own text where it has one,
  otherwise the text of its children, a soft break reading as a space."
  [node]
  (transform/->text node))

(def table-alignment
  "Returns a map suitable for Hiccup attributes with a `:text-align` property
  for a table cell, or nil when the column is not aligned."
  transform/table-alignment)

(defn ->html
  "Turns a markdown string, a Document, or a Node into HTML text. Without a
  renderer map, `jotdown.html/render` writes it in the form the specifications
  expect. With a map of Hiccup renderers, as for `->hiccup`, the rendered
  Hiccup is written as HTML."
  ([markdown]
   (cond
     (string? markdown) (html-render/render (parse markdown))
     (instance? jotdown.tree.Document markdown) (html-render/render markdown)
     :else (html-render/hiccup->html (transform/->hiccup default-hiccup-renderers markdown))))
  ([renderers markdown]
   (html-render/hiccup->html (->hiccup renderers markdown))))

;; ---- Walking a document -------------------------------------------------------

(defn root
  "The document itself, whose children are its blocks."
  [^jotdown.tree.Document doc]
  (tree/root doc))

(defn children
  "A node's children, in the order of the text."
  [^jotdown.tree.Node node]
  (.children node))

(defn first-child
  "Its first child, if it has any."
  [^jotdown.tree.Node node]
  (.first-child node))

(defn next
  "The sibling after this node, if there is one."
  [^jotdown.tree.Node node]
  (.next node))

(defn blocks
  "The top-level blocks, in order."
  [^jotdown.tree.Document doc]
  (children (root doc)))

;; ---- What a node is -------------------------------------------------------------

(defn kind
  "What the node is: a keyword, `:paragraph`, `:heading`, `:list`, `:callout`, …"
  [^jotdown.tree.Node node]
  (.kind node))

(defn form?
  "Whether the node is one of the forms of an agent's reply, or a tab of one."
  [^jotdown.tree.Node node]
  (tree/form? (.kind node)))

(defn text
  "The node's own text: a text's, a code's, a block of HTML's, a formula's LaTeX,
  a block of logic's head, a value's expression. Empty for the rest."
  [^jotdown.tree.Node node]
  (.text node))

(defn info
  "What follows a code block's fence: its language, then anything else on the
  line."
  [^jotdown.tree.Node node]
  (.info node))

(defn dest
  "A link's or an image's destination."
  [^jotdown.tree.Node node]
  (.dest node))

(defn title
  "A link's or an image's title, a form's (the text after its marker), a tab's
  label."
  [^jotdown.tree.Node node]
  (.title node))

(defn name
  "A component's name, a block of logic's `each` or `if`, a colour's hue (empty
  for `.mark` alone). Empty for the rest."
  [^jotdown.tree.Node node]
  (.name node))

(defn attributes
  "A component's attributes, as its opening tag writes them: pairs
  `[key value]` in the order written, a value `[:text \"…\"]`, `[:word \"…\"]`,
  `[:expr \"…\"]` or `:flag`; none for the rest."
  [^jotdown.tree.Node node]
  (if (= :component (.kind node))
    (widgets/attributes-of (.span-text node))
    []))

(defn start
  "An ordered list's first number; a footnote's, and a reference's to it."
  [^jotdown.tree.Node node]
  (.start node))

(defn aligns
  "A table's alignments, one a column: `:none`, `:left`, `:center` or `:right`."
  [^jotdown.tree.Node node]
  (.aligns node))

(defn heading-level
  "A heading's level, 1 to 6."
  [^jotdown.tree.Node node]
  (.payload node))

(defn list-ordered?
  "Whether a list is numbered rather than bulleted."
  [^jotdown.tree.Node node]
  (not (zero? (bit-and (.payload node) 1))))

(defn list-tight?
  "Whether no blank line parts a list's items."
  [^jotdown.tree.Node node]
  (not (zero? (bit-and (.payload node) 2))))

(defn item-task
  "Whether a list item is a task, and whether it is done: `:none`, `:todo` or
  `:done`."
  [^jotdown.tree.Node node]
  (nth tree/tasks (.payload node)))

(defn row-head?
  "Whether a table row is the header row, the one above the delimiter row."
  [^jotdown.tree.Node node]
  (pos? (.payload node)))

(defn cell-align
  "A cell's column's alignment: `:none`, `:left`, `:center` or `:right`."
  [^jotdown.tree.Node node]
  (nth tree/aligns (.payload node)))

(defn callout
  "A callout's kind: `:note`, `:tip`, `:important`, `:warning` or `:caution`."
  [^jotdown.tree.Node node]
  (nth tree/callouts (.payload node)))

(defn color-mark?
  "Whether a coloured span is marked (`.mark`) as well as or instead of a hue."
  [^jotdown.tree.Node node]
  (pos? (.payload node)))

;; ---- For tests and tools ---------------------------------------------------------

(defn node-capacity
  "The room the document's arena holds for nodes, in all."
  [^jotdown.tree.Document doc]
  (.capacity doc))

