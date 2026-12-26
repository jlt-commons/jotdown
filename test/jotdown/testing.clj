(ns jotdown.testing
  "Test-only: a document as the HTML the specifications print, and as a short
  outline of its tree, to compare a reading with what is expected. Both print
  the node kinds the way Rust's `{:?}` names them, since the specifications and
  flowdown's own cases were written against that spelling."
  (:require [clojure.string :as str]
            [jotdown.core :as fd]))

(declare children-html render)

;; ---- Kinds, as Rust's Debug prints them -----------------------------------

(defn kind-debug
  "`node`'s kind as Rust's `{:?}` prints `Kind`: `Heading(2)`, `List { ordered:
  true, tight: false }`, `Callout(Note)`."
  [node]
  (let [kind (fd/kind node)]
    (case kind
      :heading (str "Heading(" (fd/heading-level node) ")")
      :list (str "List { ordered: " (fd/list-ordered? node) ", tight: " (fd/list-tight? node) " }")
      :item (str "Item(" (case (fd/item-task node) :none "None" :todo "Todo" :done "Done") ")")
      :row (str "Row { head: " (fd/row-head? node) " }")
      :cell (str "Cell(" (case (fd/cell-align node) :none "None" :left "Left" :center "Center" :right "Right") ")")
      :callout (str "Callout(" (str/capitalize (name (fd/callout node))) ")")
      :color (str "Color { mark: " (fd/color-mark? node) " }")
      (case kind
        :document "Document" :paragraph "Paragraph" :rule "Rule" :quote "Quote"
        :code-block "CodeBlock" :html-block "HtmlBlock" :table "Table" :text "Text"
        :soft-break "SoftBreak" :hard-break "HardBreak" :emphasis "Emphasis"
        :strong "Strong" :strike "Strike" :code "Code" :link "Link" :image "Image"
        :html "Html" :steps "Steps" :tabs "Tabs" :tab "Tab" :stats "Stats"
        :pros "Pros" :cons "Cons" :details "Details" :sources "Sources" :math "Math"
        :math-block "MathBlock" :footnote-ref "FootnoteRef" :footnotes "Footnotes"
        :footnote "Footnote" :component "Component" :logic "Logic" :branch "Branch"
        :value "Value"))))

(defn kind-debug-lower
  "The same, lowercased, as the outline names the kinds it does not abbreviate."
  [node]
  (str/lower-case (kind-debug node)))

(defn debug-str
  "`text` as Rust's `{:?}` prints a `&str`: quoted, its quotes, backslashes and
  line ends escaped, a control character as `\\u{..}`."
  [^String text]
  (let [out (StringBuilder.)]
    (.append out \")
    (dotimes [i (.length text)]
      (let [c (.charAt text i)]
        (case c
          \" (.append out "\\\"")
          \\ (.append out "\\\\")
          \newline (.append out "\\n")
          \return (.append out "\\r")
          \tab (.append out "\\t")
          (if (Character/isISOControl (int c))
            (.append out (str "\\u{" (Integer/toHexString (int c)) "}"))
            (.append out c)))))
    (.append out \")
    (.toString out)))

;; ---- HTML -----------------------------------------------------------------

(defn- escape
  "Text as the specifications print it, a quote escaped wherever it stands."
  [^StringBuilder out ^String text]
  (.append out (-> text
                   (str/replace "&" "&amp;")
                   (str/replace "<" "&lt;")
                   (str/replace ">" "&gt;")
                   (str/replace "\"" "&quot;"))))

(def ^:private ascii-hex
  (set (map int "0123456789abcdefABCDEF")))

(def ^:private address-kept
  "The bytes an address keeps as they are, as the specifications print one."
  (set (map int ";/?:@&=+$,-_.!~*'()#")))

(defn- address
  "An address as the specifications print it: percent-encoded, then escaped."
  [^StringBuilder out ^String dest]
  (let [^bytes bytes (.getBytes dest)
        n (alength bytes)
        encoded (StringBuilder.)]
    (dotimes [at n]
      (let [byte (bit-and 0xff (aget bytes at))
            alphanumeric (or (<= 48 byte 57) (<= 65 byte 90) (<= 97 byte 122))
            kept (or alphanumeric
                     (address-kept byte)
                     (and (= 37 byte)
                          (ascii-hex (bit-and 0xff (aget bytes (inc at))))
                          (ascii-hex (bit-and 0xff (aget bytes (+ at 2))))))]
        (if kept
          (.append encoded (char byte))
          (.append encoded (format "%%%02X" byte)))))
    (escape out (.toString encoded))))

(defn- plain
  "The text under `node` as it reads with no formatting."
  [^StringBuilder out node]
  (doseq [child (fd/children node)]
    (.append out ^String (fd/text child))
    (plain out child)))

(defn- cr
  [^StringBuilder out]
  (when (and (pos? (.length out)) (not= \newline (.charAt out (dec (.length out)))))
    (.append out \newline)))

(defn- wrap [node ^String tag ^StringBuilder out]
  (.append out "<")
  (.append out tag)
  (.append out ">")
  (children-html node false out)
  (.append out "</")
  (.append out tag)
  (.append out ">"))

(defn- verbatim [node ^String tag ^StringBuilder out]
  (.append out "<")
  (.append out tag)
  (.append out ">")
  (escape out (fd/text node))
  (.append out "</")
  (.append out (first (str/split tag #" ")))
  (.append out ">"))

(defn- block [node ^String tag ^StringBuilder out]
  (cr out)
  (.append out "<")
  (.append out tag)
  (.append out ">\n")
  (children-html node false out)
  (cr out)
  (.append out "</")
  (.append out (first (str/split tag #" ")))
  (.append out ">\n"))

(defn- children-html
  [node tight ^StringBuilder out]
  (doseq [child (fd/children node)]
    (render child tight out)))

(defn- table-html [node ^StringBuilder out]
  (cr out)
  (.append out "<table>\n")
  (let [body? (volatile! false)]
    (doseq [row (fd/children node)]
      (let [head (and (= :row (fd/kind row)) (fd/row-head? row))]
        (cond head (.append out "<thead>\n")
              (not @body?) (do (vreset! body? true) (.append out "<tbody>\n")))
        (.append out "<tr>\n")
        (doseq [cell (fd/children row)]
          (let [tag (if head "th" "td")]
            (.append out "<")
            (.append out tag)
            (doseq [align [:left :center :right]]
              (when (and (= :cell (fd/kind cell)) (= align (fd/cell-align cell)))
                (.append out (str " align=\"" (str/lower-case (name align)) "\""))))
            (.append out ">")
            (children-html cell false out)
            (.append out "</")
            (.append out tag)
            (.append out ">\n")))
        (.append out "</tr>\n")
        (when head (.append out "</thead>\n"))))
    (when @body? (.append out "</tbody>\n"))
    (.append out "</table>\n")))

(defn- link-html [node ^StringBuilder out]
  (let [image (= :image (fd/kind node))]
    (.append out (if image "<img src=\"" "<a href=\""))
    (address out (fd/dest node))
    (.append out "\"")
    (when image
      (let [alt (StringBuilder.)]
        (plain alt node)
        (.append out " alt=\"")
        (escape out (.toString alt))
        (.append out "\"")))
    (when-not (str/blank? (fd/title node))
      (.append out " title=\"")
      (escape out (fd/title node))
      (.append out "\""))
    (if image
      (.append out " />")
      (do (.append out ">")
          (children-html node false out)
          (.append out "</a>")))))

(defn- render
  [node tight ^StringBuilder out]
  (case (fd/kind node)
    :paragraph (if tight
                 (children-html node false out)
                 (do (cr out) (wrap node "p" out) (.append out \newline)))
    :heading (do (cr out)
                 (wrap node (str "h" (fd/heading-level node)) out)
                 (.append out \newline))
    :rule (do (cr out) (.append out "<hr />\n"))
    :quote (block node "blockquote" out)
    :list (let [ordered (fd/list-ordered? node)
                tag (if ordered "ol" "ul")]
            (cr out)
            (if (and ordered (not= 1 (fd/start node)))
              (.append out (str "<ol start=\"" (fd/start node) "\">\n"))
              (.append out (str "<" tag ">\n")))
            (children-html node (fd/list-tight? node) out)
            (cr out)
            (.append out (str "</" tag ">\n")))
    :item (do (.append out "<li>")
              (case (fd/item-task node)
                :todo (.append out "<input disabled=\"\" type=\"checkbox\"> ")
                :done (.append out "<input checked=\"\" disabled=\"\" type=\"checkbox\"> ")
                :none nil)
              (children-html node tight out)
              (.append out "</li>\n"))
    :code-block (do (cr out)
                    (.append out "<pre><code")
                    (when-let [language (first (remove str/blank? (str/split (fd/info node) #"\s+")))]
                      (.append out " class=\"language-")
                      (escape out language)
                      (.append out "\""))
                    (.append out ">")
                    (escape out (fd/text node))
                    (.append out "</code></pre>\n"))
    :html-block (do (cr out)
                    (.append out ^String (str/replace (fd/text node) #"\n+$" ""))
                    (.append out \newline))
    :table (table-html node out)
    :text (escape out (fd/text node))
    :soft-break (.append out \newline)
    :hard-break (.append out "<br />\n")
    :emphasis (wrap node "em" out)
    :strong (wrap node "strong" out)
    :strike (wrap node "del" out)
    :code (verbatim node "code" out)
    :link (link-html node out)
    :image (link-html node out)
    :html (.append out ^String (fd/text node))
    :math (verbatim node "span class=\"math\"" out)
    :math-block (do (cr out)
                    (verbatim node "div class=\"math\"" out)
                    (.append out \newline))
    :footnote-ref (.append out (str "<sup>" (fd/start node) "</sup>"))
    :footnotes (do (cr out)
                   (.append out "<section class=\"footnotes\">\n<ol>\n")
                   (children-html node false out)
                   (.append out "</ol>\n</section>\n"))
    :footnote (do (cr out)
                  (.append out (str "<li value=\"" (fd/start node) "\">\n"))
                  (children-html node false out)
                  (cr out)
                  (.append out "</li>\n"))
    (block node (str "form kind=\"" (kind-debug node) "\"") out)))

(defn html
  "The document as the HTML the specifications expect of it."
  [doc]
  (let [out (StringBuilder.)]
    (children-html (fd/root doc) false out)
    (.toString out)))

;; ---- Outline --------------------------------------------------------------

(defn- outline-of
  [node ^StringBuilder out]
  (let [kind (fd/kind node)
        text (fd/text node)
        own (case kind
              :text (debug-str text)
              :code (str "code" (debug-str text))
              :code-block (str "pre[" (fd/info node) "]" (debug-str text))
              :math (str "math" (debug-str text))
              :math-block (str "mathblock" (debug-str text))
              :footnote-ref (str "ref[" (fd/start node) "]")
              nil)]
    (if own
      (.append out own)
      (let [name (case kind
                   :paragraph "p"
                   :heading (str "h" (fd/heading-level node))
                   :list (if (fd/list-ordered? node) "ol" "ul")
                   :item (let [task (fd/item-task node)]
                           (if (= :none task) "li" (str "li[" (case task :todo "Todo" :done "Done") "]")))
                   :link (str "a[" (fd/dest node) "]")
                   :strong "b"
                   :emphasis "i"
                   :soft-break "br"
                   :callout (name (fd/callout node))
                   :footnote (str "note[" (fd/start node) "]")
                   (kind-debug-lower node))]
        (.append out name)
        (when-not (str/blank? (fd/title node))
          (.append out (str "<" (fd/title node) ">")))
        (when (fd/first-child node)
          (.append out "(")
          (doseq [[index child] (map-indexed vector (fd/children node))]
            (when (pos? index) (.append out " "))
            (outline-of child out))
          (.append out ")"))))))

(defn outline
  "The document's tree on one line: each node its name, its title, its children
  in brackets."
  [doc]
  (let [out (StringBuilder.)]
    (doseq [[index block] (map-indexed vector (fd/blocks doc))]
      (when (pos? index) (.append out " "))
      (outline-of block out))
    (.toString out)))
