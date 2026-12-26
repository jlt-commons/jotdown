(ns jotdown.render
  "One reading of a document's tree, written to a builder: what each node means
  as an element, its attributes and its children lives here once. `jotdown.html`
  prints the elements as HTML text and `jotdown.hiccup` keeps them as data."
  (:require [clojure.string :as str]
            [jotdown.tree :as tree]))

(defprotocol Builder
  "What a renderer writes the tree into. `flags` say how an element sits among
  the text: an opener or a void element takes `flag-start-cr`, `flag-open-nl`
  and `flag-self-close`; a closer takes `flag-close-cr` and `flag-end-nl`; raw
  output takes `flag-start-cr` and `flag-end-nl`. Hiccup ignores the layout
  flags; HTML uses them to write the newlines the specifications expect."
  (-open! [builder tag attrs flags])
  (-close! [builder tag flags])
  (-void! [builder tag attrs flags])
  (-text! [builder text])
  (-raw! [builder text flags]))

(def flag-start-cr 1)
(def flag-open-nl 2)
(def flag-close-cr 4)
(def flag-end-nl 8)
(def flag-self-close 16)

;; ---- Kinds, as Rust's Debug prints them -----------------------------------

(defn kind-debug
  "`node`'s kind as Rust's `{:?}` prints `Kind`: `Heading(2)`, `List { ordered:
  true, tight: false }`, `Callout(Note)`."
  [^jotdown.tree.Node node]
  (let [kind (.kind node)]
    (case kind
      :heading (str "Heading(" (.payload node) ")")
      :list (str "List { ordered: " (str (not (zero? (bit-and (.payload node) 1))))
                 ", tight: " (str (not (zero? (bit-and (.payload node) 2)))) " }")
      :item (str "Item(" (case (.payload node) 0 "None" 1 "Todo" 2 "Done" "None") ")")
      :row (str "Row { head: " (str (pos? (.payload node))) " }")
      :cell (str "Cell(" (case (.payload node) 0 "None" 1 "Left" 2 "Center" 3 "Right" "None") ")")
      :callout (str "Callout(" (str/capitalize (name (nth tree/callouts (.payload node)))) ")")
      :color (str "Color { mark: " (str (pos? (.payload node))) " }")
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
  "The same, lowercased, as an outline names the kinds it does not abbreviate."
  [node]
  (str/lower-case (kind-debug node)))

;; ---- Shared pieces of the tree's rendering ---------------------------------

(def ^:private ascii-hex
  (set (map int "0123456789abcdefABCDEF")))

(def ^:private address-kept
  "The bytes an address keeps as they are."
  (set (map int ";/?:@&=+$,-_.!~*'()#")))

(def ^:private hex-digits "0123456789ABCDEF")

(defn- address
  "A destination percent-encoded, as the specifications print it. HTML escapes
  the result when it writes the attribute; hiccup keeps it as the value."
  [^String dest]
  (let [^bytes bytes (.getBytes dest)
        n (alength bytes)
        out (StringBuilder.)]
    (dotimes [at n]
      (let [byte (bit-and 0xff (aget bytes at))
            alphanumeric (or (<= 48 byte 57) (<= 65 byte 90) (<= 97 byte 122))
            kept (or alphanumeric
                     (address-kept byte)
                     (and (== 37 byte)
                          (< (+ at 2) n)
                          (ascii-hex (bit-and 0xff (aget bytes (inc at))))
                          (ascii-hex (bit-and 0xff (aget bytes (+ at 2))))))]
        (if kept
          (.append out (char byte))
          (do (.append out \%)
              (.append out (.charAt hex-digits (quot byte 16)))
              (.append out (.charAt hex-digits (rem byte 16)))))))
    (.toString out)))

(defn- plain-text
  "The text under `node` as it reads with no formatting."
  [^jotdown.tree.Node node]
  (let [out (StringBuilder.)]
    (letfn [(walk [^jotdown.tree.Node n]
              (loop [child (.first-child n)]
                (when child
                  (.append out ^String (.text child))
                  (walk child)
                  (recur (.next child)))))]
      (walk node))
    (.toString out)))

(defn- trim-trailing-newlines
  [^String text]
  (let [n (.length text)]
    (loop [end n]
      (if (and (pos? end) (= \newline (.charAt text (dec end))))
        (recur (dec end))
        (if (= end n) text (subs text 0 end))))))

(defn- info-language
  [^jotdown.tree.Node node]
  (let [info (.info node)]
    (when-not (str/blank? info)
      (first (remove str/blank? (str/split info #"\s+"))))))

(def ^:private heading-tags [:h1 :h2 :h3 :h4 :h5 :h6])

(declare render-node render-children)

(defn- render-children
  [builder ^jotdown.tree.Node node tight]
  (loop [child (.first-child node)]
    (when child
      (render-node builder child tight)
      (recur (.next child)))))

(defn- render-table-row
  [builder ^jotdown.tree.Node row head]
  (-open! builder :tr nil (bit-or flag-start-cr flag-open-nl))
  (loop [cell (.first-child row)]
    (when cell
      (let [tag (if head :th :td)
            align (nth tree/aligns (.payload cell))
            attrs (if (= align :none) nil [[:align (name align)]])]
        (-open! builder tag attrs 0)
        (render-children builder cell false)
        (-close! builder tag flag-end-nl))
      (recur (.next cell))))
  (-close! builder :tr (bit-or flag-close-cr flag-end-nl)))

(defn- render-table
  [builder ^jotdown.tree.Node node]
  (-open! builder :table nil (bit-or flag-start-cr flag-open-nl))
  (let [body? (volatile! false)]
    (loop [row (.first-child node)]
      (when row
        (let [head (and (= :row (.kind row)) (pos? (.payload row)))]
          (if head
            (do (-open! builder :thead nil (bit-or flag-start-cr flag-open-nl))
                (render-table-row builder row true)
                (-close! builder :thead (bit-or flag-close-cr flag-end-nl)))
            (do (when-not @body?
                  (vreset! body? true)
                  (-open! builder :tbody nil (bit-or flag-start-cr flag-open-nl)))
                (render-table-row builder row false))))
        (recur (.next row))))
    (when @body?
      (-close! builder :tbody (bit-or flag-close-cr flag-end-nl))))
  (-close! builder :table (bit-or flag-close-cr flag-end-nl)))

(defn- render-link
  [builder ^jotdown.tree.Node node image?]
  (let [dest (address (.dest node))
        title (.title node)
        titled (not (str/blank? title))]
    (if image?
      (let [alt (plain-text node)]
        (-void! builder :img
                (if titled
                  [[:src dest] [:alt alt] [:title title]]
                  [[:src dest] [:alt alt]])
                flag-self-close))
      (do (-open! builder :a
                  (if titled
                    [[:href dest] [:title title]]
                    [[:href dest]])
                  0)
          (render-children builder node false)
          (-close! builder :a 0)))))

(defn- render-form
  [builder ^jotdown.tree.Node node]
  (-open! builder :form [[:kind (kind-debug node)]]
          (bit-or flag-start-cr flag-open-nl))
  (render-children builder node false)
  (-close! builder :form (bit-or flag-close-cr flag-end-nl)))

(defn- render-node
  [builder ^jotdown.tree.Node node tight]
  (case (.kind node)
    :paragraph
    (if tight
      (render-children builder node false)
      (do (-open! builder :p nil flag-start-cr)
          (render-children builder node false)
          (-close! builder :p flag-end-nl)))

    :heading
    (let [tag (nth heading-tags (dec (.payload node)))]
      (-open! builder tag nil flag-start-cr)
      (render-children builder node false)
      (-close! builder tag flag-end-nl))

    :rule
    (-void! builder :hr nil (bit-or flag-start-cr flag-end-nl flag-self-close))

    :quote
    (do (-open! builder :blockquote nil (bit-or flag-start-cr flag-open-nl))
        (render-children builder node false)
        (-close! builder :blockquote (bit-or flag-close-cr flag-end-nl)))

    :list
    (let [payload (.payload node)
          ordered (not (zero? (bit-and payload 1)))
          list-tight (not (zero? (bit-and payload 2)))
          tag (if ordered :ol :ul)
          start (.start node)
          attrs (when (and ordered (not= 1 start)) [[:start start]])]
      (-open! builder tag attrs (bit-or flag-start-cr flag-open-nl))
      (render-children builder node list-tight)
      (-close! builder tag (bit-or flag-close-cr flag-end-nl)))

    :item
    (do (-open! builder :li nil 0)
        (case (.payload node)
          1 (do (-void! builder :input [[:disabled true] [:type "checkbox"]] 0)
                (-text! builder " "))
          2 (do (-void! builder :input
                        [[:checked true] [:disabled true] [:type "checkbox"]] 0)
                (-text! builder " "))
          nil)
        (render-children builder node tight)
        (-close! builder :li flag-end-nl))

    :code-block
    (let [language (info-language node)
          attrs (when language [[:class (str "language-" language)]])]
      (-open! builder :pre nil flag-start-cr)
      (-open! builder :code attrs 0)
      (-text! builder (.text node))
      (-close! builder :code 0)
      (-close! builder :pre flag-end-nl))

    :html-block
    (-raw! builder (trim-trailing-newlines (.text node))
           (bit-or flag-start-cr flag-end-nl))

    :table (render-table builder node)

    :text (-text! builder (.text node))

    :soft-break (-text! builder "\n")

    :hard-break
    (-void! builder :br nil (bit-or flag-end-nl flag-self-close))

    :emphasis
    (do (-open! builder :em nil 0)
        (render-children builder node false)
        (-close! builder :em 0))

    :strong
    (do (-open! builder :strong nil 0)
        (render-children builder node false)
        (-close! builder :strong 0))

    :strike
    (do (-open! builder :del nil 0)
        (render-children builder node false)
        (-close! builder :del 0))

    :code
    (do (-open! builder :code nil 0)
        (-text! builder (.text node))
        (-close! builder :code 0))

    :link (render-link builder node false)

    :image (render-link builder node true)

    :html (-raw! builder (.text node) 0)

    :math
    (do (-open! builder :span [[:class "math"]] 0)
        (-text! builder (.text node))
        (-close! builder :span 0))

    :math-block
    (do (-open! builder :div [[:class "math"]] flag-start-cr)
        (-text! builder (.text node))
        (-close! builder :div flag-end-nl))

    :footnote-ref
    (do (-open! builder :sup nil 0)
        (-text! builder (str (.start node)))
        (-close! builder :sup 0))

    :footnotes
    (do (-open! builder :section [[:class "footnotes"]]
                (bit-or flag-start-cr flag-open-nl))
        (-open! builder :ol nil (bit-or flag-start-cr flag-open-nl))
        (render-children builder node false)
        (-close! builder :ol (bit-or flag-close-cr flag-end-nl))
        (-close! builder :section (bit-or flag-close-cr flag-end-nl)))

    :footnote
    (do (-open! builder :li [[:value (.start node)]]
                (bit-or flag-start-cr flag-open-nl))
        (render-children builder node false)
        (-close! builder :li (bit-or flag-close-cr flag-end-nl)))

    (render-form builder node)))

(defn render-document
  "Write `doc` through `builder`, in the order of the text."
  [doc builder]
  (render-children builder (tree/root doc) false)
  builder)
