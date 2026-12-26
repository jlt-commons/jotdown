(ns jotdown.forms
  "The forms of an agent's reply: a quote whose first line is a marker
  (`> [!STEPS]`) is a callout, stages in order, variants side by side, figures,
  the case for and against, a folded section or a list of sources. A form is
  asked for by its marker and never guessed; one with nothing it can take stays
  the quote it was written as."
  (:require [clojure.string :as str]
            [jotdown.scan :as scan]
            [jotdown.tree :as tree])
  (:import [java.util Arrays]))

(def forms
  "Every form by its marker's name: what is read here (and what the prompt
  teaches), as `[name tag payload]`."
  [["NOTE" :callout 0]
   ["TIP" :callout 1]
   ["IMPORTANT" :callout 2]
   ["WARNING" :callout 3]
   ["CAUTION" :callout 4]
   ["STEPS" :steps 0]
   ["TABS" :tabs 0]
   ["STATS" :stats 0]
   ["PROS" :pros 0]
   ["CONS" :cons 0]
   ["DETAILS" :details 0]
   ["SOURCES" :sources 0]])

(def longest
  "The longest marker's name, `IMPORTANT`."
  9)

(def ^:private by-name
  (into {} (map (fn [[name :as form]] [name form])) forms))

(defn form
  "The form a marker's name asks for, whatever its case: `[name tag payload]`, or
  nil."
  [^String name]
  (by-name (str/upper-case name)))

(def ^:private t-heading (tree/kind-tags :heading))
(def ^:private t-list (tree/kind-tags :list))
(def ^:private t-tab (tree/kind-tags :tab))
(def ^:private t-rule (tree/kind-tags :rule))
(def ^:private t-text (tree/kind-tags :text))
(def ^:private t-code (tree/kind-tags :code))
(def ^:private breaks #{(tree/kind-tags :soft-break) (tree/kind-tags :hard-break)})

(defn- after
  "The block right after `from`: `[tag payload]`, or nil."
  [^jotdown.tree.Document doc ^long from]
  (let [next (.next doc from)]
    (when (not= next tree/none)
      [(.tag doc next) (tree/payload-of (.kind doc next))])))

(defn- takes
  "Whether what the form takes is right after `from`: a list, or the heading of
  the first tab."
  [^jotdown.tree.Document doc tag ^long from]
  (let [after (after doc from)]
    (if (= tag :tabs)
      (= t-heading (first after))
      (= t-list (first after)))))

(defn- plain
  "The text under `node` as it reads with no formatting."
  [^jotdown.tree.Document doc ^long node]
  (let [^StringBuilder out (StringBuilder.)]
    (letfn [(walk [^long node]
              (loop [child (.first doc node)]
                (when (not= child tree/none)
                  (let [tag (.tag doc child)]
                    (cond
                      (or (= tag t-text) (= tag t-code))
                      (.append out ^String (.text doc (.span-start doc child) (.span-end doc child)))
                      (contains? breaks tag)
                      (.append out \space)
                      :else (walk child)))
                  (recur (.next doc child)))))]
      (walk node))
    (.toString out)))

(declare tabs)

(defn marker
  "The marker a quote's first paragraph starts with, read: the quote made the
  form it names, its title the rest of the marker's line. `text` is the
  paragraph's bytes, addressed from `base`; the tabs it makes are added to the
  atom `made`. How much of the text the marker took, 0 when it names no form it
  can take."
  [^jotdown.tree.Document doc ^long quote ^long paragraph ^bytes text ^long base made]
  (let [n (alength text)
        ;; Most quotes open with no marker, and a marker's name is short: neither
        ;; is searched far.
        close (when (and (<= 2 n) (== 91 (aget text 0)) (== 33 (aget text 1)))
                (loop [i 2]
                  (cond
                    (>= i (min n (+ 2 longest 2))) nil
                    (== 93 (aget text i)) i
                    :else (recur (inc i)))))
        kind (when close (form (String. ^bytes (Arrays/copyOfRange text 2 close))))]
    (if (or (nil? close) (nil? kind))
      0
      (let [[name tag payload] kind
            line (loop [i close]
                   (if (and (< i n) (not= 10 (aget text i)))
                     (recur (inc i))
                     i))
            tr (scan/trimmed text (inc close) line)
            start (scan/lo tr)
            end (scan/hi tr)
            callout (= tag :callout)
            ;; A callout's line with formatting on it is the first line of its text, not a title.
            body (and callout (scan/any-formatting? text start end))
            taken (if body start (min (inc line) n))
            empty (scan/all-blank? text taken n)
            ;; The content is quoted with the marker, or follows the quote.
            quoted (and empty (not callout) (not= tag :details) (takes doc tag paragraph))
            after (and empty (not callout) (not= tag :details)
                       (= tree/none (.next doc paragraph))
                       (takes doc tag quote))]
        (if (and (not callout) (not= tag :details) (not quoted) (not after))
          0
          (do (when (or quoted after)
                (let [next (.next doc (if quoted paragraph quote))]
                  (if (= tag :tabs)
                    (tabs doc quote next quoted made)
                    (when after
                      (.unlink doc next)
                      (.append doc quote next)))))
              (.set-kind doc quote (tree/kind tag payload))
              (when-not body
                (.set-extra doc quote (+ base start) (+ base end)))
              (when empty
                (.unlink doc paragraph))
              taken))))))

(defn- tabs
  "The blocks from `next` on made the tabs of `node`: each heading of the first
  one's level opens a tab, its first block until its label is read. `quoted`
  with the marker, they are the node's children; else they follow it, up to a
  shallower heading, a rule (which only ends them) or the end. A rule right
  before a heading of that level parts two tabs instead (models write one
  between variants) and is dropped. The tabs are made as the marker is read,
  before the markers after it are: one of those that stands in a tab then takes
  only what is in that tab."
  [^jotdown.tree.Document doc ^long node ^long next quoted made]
  (let [first-kind [(.tag doc next) (tree/payload-of (.kind doc next))]
        ends (fn [kind]
               (if (and (= t-heading (first kind)) (= t-heading (first first-kind)))
                 (and (not quoted) (< (second kind) (second first-kind)))
                 ;; The tabs made so far stand after the blocks quoted with the marker.
                 (= t-tab (first kind))))]
    (loop [next next tab tree/none]
      (when (and (not= next tree/none)
                 (not (ends [(.tag doc next) (tree/payload-of (.kind doc next))])))
        (let [block next
              kind [(.tag doc block) (tree/payload-of (.kind doc block))]
              parts (= first-kind (after doc block))
              next (.next doc block)]
          (.unlink doc block)
          (if (and (not quoted) (= t-rule (first kind)))
            (when parts
              (recur next tab))
            (let [tab (if (= kind first-kind)
                        (let [tab (.push doc node (tree/kind :tab 0) 0)]
                          (swap! made conj tab)
                          tab)
                        tab)]
              (.append doc tab block)
              (recur next tab))))))))

(defn labels
  "The heading each tab opens with made its label."
  [^jotdown.tree.Document doc made]
  (let [^bytes source (.source-bytes doc)]
    (doseq [tab @made]
      (let [heading (.first doc tab)
            ^String text (plain doc heading)
            ^bytes bytes (.getBytes text)
            start (+ (alength source) (.own-length doc))]
        (.room doc)
        (.write-bytes doc bytes 0 (alength bytes))
        (.set-extra doc tab start (+ start (alength bytes)))
        (.unlink doc heading)))))
