(ns jotdown.testing
  "Test-only: a document's HTML (through `jotdown.html`) and a short outline of
  its tree, to compare a reading with what is expected. The outline prints the
  node kinds the way Rust's `{:?}` names them, since the specifications and
  flowdown's own cases were written against that spelling."
  (:require [clojure.string :as str]
            [jotdown.core :as fd]
            [jotdown.html :as html-render]
            [jotdown.render :as render]))

;; ---- Kinds, as Rust's Debug prints them -----------------------------------

(defn kind-debug
  "`node`'s kind as Rust's `{:?}` prints `Kind`: `Heading(2)`, `List { ordered:
  true, tight: false }`, `Callout(Note)`."
  [node]
  (render/kind-debug node))

(defn kind-debug-lower
  "The same, lowercased, as the outline names the kinds it does not abbreviate."
  [node]
  (render/kind-debug-lower node))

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

(defn html
  "The document as the HTML the specifications expect of it."
  [doc]
  (html-render/render doc))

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
