(ns jotdown.core
  "Markdown as a language model writes it, read into a tree: the blocks line by
  line (`jotdown.blocks`), then each paragraph's text (`jotdown.inline`), every
  node in one arena (`jotdown.tree`), a reply's forms by their markers
  (`jotdown.forms`), what a model is told to write them (`prompt`), and the
  components of Generative Markdown (`jotdown.widgets`). A document is written
  out as HTML text (`html`) or as hiccup data (`hiccup`).

  ```clojure
  (require '[jotdown.core :as fd])
  (let [doc (fd/parse \"> [!WARNING] Downtime\\n> The table locks.\\n\")]
        callout (first (fd/blocks doc))]
    (fd/kind callout)   ;=> :callout
    (fd/callout callout);=> :warning
    (fd/title callout)) ;=> \"Downtime\"
  ```"
  (:refer-clojure :exclude [name next])
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [jotdown.blocks :as blocks]
            [jotdown.hiccup :as hiccup-render]
            [jotdown.html :as html-render]
            [jotdown.inline :as inline]
            [jotdown.tree :as tree]
            [jotdown.widgets :as widgets]))

(defn parse-as
  "`text` read as `dialect` has it: `:commonmark` (the specification and nothing
  else), `:github` (with its tables, strikethrough, task lists, bare links and
  footnotes) or `:reply` (with the forms too). Any text is a document: nothing
  fails, and a reply cut mid-stream reads as far as it goes."
  [^String text dialect]
  (let [reads (case dialect
                :commonmark {:gfm false :forms false :math false :widgets nil}
                :github {:gfm true :forms false :math false :widgets nil}
                :reply {:gfm true :forms true :math true :widgets nil})
        ^jotdown.tree.Document doc (tree/document text)
        ^jotdown.blocks.Blocks b (blocks/read doc reads)]
    (inline/read doc (.definitions b) (.footnotes b) reads)))

(defn parse
  "`text` read as an agent's reply."
  [text]
  (parse-as text :reply))

(defn parse-widgets
  "`text` read as an agent's reply (as `parse` reads it), with the components
  `widgets` names (`{:blocks [...] :inlines [...] :colors true}`), blocks of
  logic, values and, when asked, coloured words. Any text is a document."
  [text widgets]
  (widgets/parse-widgets text widgets))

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

(def ^:private prompt-text
  (delay (str/trimr (slurp (io/resource "jotdown/prompt.md")))))

(defn prompt
  "What a model is told so that it writes the forms read here: a section for a
  system prompt or a context."
  []
  @prompt-text)
