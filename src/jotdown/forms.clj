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

(def ^:private f-note ["NOTE" :callout 0 (tree/kind :callout 0)])
(def ^:private f-tip ["TIP" :callout 1 (tree/kind :callout 1)])
(def ^:private f-important ["IMPORTANT" :callout 2 (tree/kind :callout 2)])
(def ^:private f-warning ["WARNING" :callout 3 (tree/kind :callout 3)])
(def ^:private f-caution ["CAUTION" :callout 4 (tree/kind :callout 4)])
(def ^:private f-steps ["STEPS" :steps 0 (tree/kind :steps 0)])
(def ^:private f-tabs ["TABS" :tabs 0 (tree/kind :tabs 0)])
(def ^:private f-stats ["STATS" :stats 0 (tree/kind :stats 0)])
(def ^:private f-pros ["PROS" :pros 0 (tree/kind :pros 0)])
(def ^:private f-cons ["CONS" :cons 0 (tree/kind :cons 0)])
(def ^:private f-details ["DETAILS" :details 0 (tree/kind :details 0)])
(def ^:private f-sources ["SOURCES" :sources 0 (tree/kind :sources 0)])

(defn- name-is?
  "Whether `text` from `from` to `to` is `name`, ASCII, in any case."
  [^bytes text ^long from ^long to ^String name]
  (let [n (- to from)]
    (and (== n (.length name))
         (loop [j 0]
           (if (< j n)
             (let [c (bit-and (aget text (+ from j)) 0xff)
                   u (if (<= 97 c 122) (- c 32) c)]
               (if (== u (int (.charAt name j)))
                 (recur (inc j))
                 false))
             true)))))

(defn- form-bytes
  "The form the bytes from `from` to `to` name, or nil: no String made."
  [^bytes text ^long from ^long to]
  (let [len (- to from)
        c0 (if (pos? len)
             (let [c (bit-and (aget text from) 0xff)]
               (if (<= 97 c 122) (- c 32) c))
             0)]
    (cond
      (and (== len 9) (== c0 73) (name-is? text from to "IMPORTANT")) f-important
      (== len 7)
      (cond
        (and (== c0 87) (name-is? text from to "WARNING")) f-warning
        (and (== c0 67) (name-is? text from to "CAUTION")) f-caution
        (and (== c0 68) (name-is? text from to "DETAILS")) f-details
        (and (== c0 83) (name-is? text from to "SOURCES")) f-sources
        :else nil)
      (== len 5)
      (cond
        (and (== c0 83) (name-is? text from to "STEPS")) f-steps
        (and (== c0 83) (name-is? text from to "STATS")) f-stats
        :else nil)
      (== len 4)
      (cond
        (and (== c0 78) (name-is? text from to "NOTE")) f-note
        (and (== c0 84) (name-is? text from to "TABS")) f-tabs
        (and (== c0 80) (name-is? text from to "PROS")) f-pros
        (and (== c0 67) (name-is? text from to "CONS")) f-cons
        :else nil)
      (and (== len 3) (== c0 84) (name-is? text from to "TIP")) f-tip
      :else nil)))

(defn form
  "The form a marker's name asks for, whatever its case: `[name tag payload]`, or
  nil."
  [^String name]
  (by-name (str/upper-case name)))

(def ^:private t-heading (tree/kind-tags :heading))
(def ^:private t-list (tree/kind-tags :list))
(def ^:private t-tab (tree/kind-tags :tab))
(def ^:private t-rule (tree/kind-tags :rule))
(def ^:private k-tab (tree/kind :tab 0))
(def ^:private t-text (tree/kind-tags :text))
(def ^:private t-code (tree/kind-tags :code))
(def ^:private breaks #{(tree/kind-tags :soft-break) (tree/kind-tags :hard-break)})



(defn- takes
  "Whether what the form takes is right after `from`: a list, or the heading of
  the first tab."
  [^jotdown.tree.Document doc tag ^long from]
  (let [nxt (.next doc from)]
    (if (= tag :tabs)
      (and (not= nxt tree/none) (== t-heading (.tag doc nxt)))
      (and (not= nxt tree/none) (== t-list (.tag doc nxt))))))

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
  form it names, its title the rest of the marker's line. `bytes` holds the
  paragraph from `from` on, `len` bytes long, at the document's `base`. The tabs
  it makes are added to the atom `made`. How much of the text the marker took,
  0 when it names no form it can take."
  [^jotdown.tree.Document doc ^long quote ^long paragraph ^bytes bytes ^long from
   ^long len ^long base made]
  (let [close (when (and (<= 2 len)
                         (== 91 (bit-and (aget bytes from) 0xff))
                         (== 33 (bit-and (aget bytes (inc from)) 0xff)))
                (loop [i 2]
                  (cond
                    (>= i (min len (+ 2 longest 2))) nil
                    (== 93 (bit-and (aget bytes (+ from i)) 0xff)) i
                    :else (recur (inc i)))))
        kind (when close (form-bytes bytes (+ from 2) (+ from close)))]
    (if (or (nil? close) (nil? kind))
      0
      (let [tag (nth kind 1)
            payload (nth kind 2)
            line (loop [i close]
                   (if (and (< i len) (not= 10 (bit-and (aget bytes (+ from i)) 0xff)))
                     (recur (inc i))
                     i))
            ^long tr (scan/trimmed bytes (+ from (inc close)) (+ from line))
            start (- (scan/lo tr) from)
            end (- (scan/hi tr) from)
            callout (= tag :callout)
            ;; A callout's line with formatting on it is the first line of its text, not a title.
            body (and callout (scan/any-formatting? bytes (+ from start) (+ from end)))
            taken (if body start (min (inc line) len))
            empty (scan/all-blank? bytes (+ from taken) (+ from len))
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
              (.set-kind doc quote (nth kind 3))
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
  (let [first-tag (.tag doc next)
        first-payload (tree/payload-of (.kind doc next))]
    (loop [next next tab tree/none]
      (when (not= next tree/none)
        (let [tag (.tag doc next)
              payload (tree/payload-of (.kind doc next))
              ends? (if (and (== tag t-heading) (== first-tag t-heading))
                      (and (not quoted) (< payload first-payload))
                      (== tag t-tab))]
          (when-not ends?
            (let [block next
                  nxt (.next doc block)
                  a (.next doc block)
                  parts (and (not= a tree/none)
                             (== first-tag (.tag doc a))
                             (== first-payload (tree/payload-of (.kind doc a))))
                  next nxt]
              (.unlink doc block)
              (if (and (not quoted) (== tag t-rule))
                (when parts
                  (recur next tab))
                (let [tab (if (and (== tag first-tag) (== payload first-payload))
                            (let [tab (.push doc node k-tab 0)]
                              (swap! made conj tab)
                              tab)
                            tab)]
                  (.append doc tab block)
                  (recur next tab))))))))))
(defn labels
  "The heading each tab opens with made its label."
  [^jotdown.tree.Document doc made]
  (let [^bytes source (.source-bytes doc)]
    (doseq [tab @made]
      (let [heading (.first doc tab)
            ^String text (plain doc heading)
            start (+ (alength source) (.own-length doc))]
        (.write-string doc text)
        (.set-extra doc tab start (+ (alength source) (.own-length doc)))
        (.unlink doc heading)))))
