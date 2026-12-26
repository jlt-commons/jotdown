(ns jotdown.refs
  "Link reference definitions (`[label]: destination \"title\"`), kept by their
  label for the links that name them. The first definition of a label is the
  one told."
  (:refer-clojure :exclude [short])
  (:require [clojure.string :as str]
            [jotdown.entity :as entity]
            [jotdown.link :as link]
            [jotdown.scan :as scan]))

(def short
  "A label of at most this many bytes, all ASCII, is compared with no
  allocation."
  64)

(defn normalize
  "A label as two labels are compared: its whitespace collapsed, its case
  folded (lower, then upper: the way `ß` and the final sigma fold)."
  [^String label]
  (str/join " " (map #(str/upper-case (str/lower-case %)) (scan/split-whitespace label))))

(defn- ascii-space
  [^String text i]
  (let [c (int (.charAt text i))]
    (or (= c 32) (<= 9 c 13) (= c 0x0b))))

(defn folded
  "What `normalize` makes of a short label of ASCII alone: most labels. Nil
  when the label is too long or holds a character past ASCII, and the slow way
  is left to it."
  [^String label]
  (when (and (<= (.length label) short)
             (every? #(<= (int %) 127) label))
    (let [out (StringBuilder.)]
      (loop [i 0 gap false]
        (if (< i (.length label))
          (if (ascii-space label i)
            (recur (inc i) (pos? (.length out)))
            (do (when gap (.append out \space))
                (.append out (char (scan/ascii-upper (int (.charAt label i)))))
                (recur (inc i) false)))
          (.toString out))))))

(defn keyed
  "What `find` makes of `label` as a key of a table by labels: folded in place
  when it is short."
  [label find]
  (if-let [key (folded label)]
    (find key)
    (find (normalize label))))

(defn refs
  "No definitions yet."
  []
  (atom {}))

(defn none?
  [definitions]
  (empty? @definitions))

(defn get-def
  "The definition `label` names, `{:dest [start end] :title ([start end] or nil)}`,
  or nil."
  [definitions label]
  (when-not (empty? @definitions)
    (keyed label @definitions)))

(defn- line-end
  "Past the spaces that end a line at `at`, when nothing else is left on it."
  [^bytes text at]
  (let [n (alength text)
        at (loop [at at]
              (if (and (< at n) (scan/is-space (aget text at)))
                (recur (inc at))
                at))]
    (cond
      (>= at n) at
      (== 10 (aget text at)) (inc at)
      :else nil)))

(defn define!
  "The definition `text` starts with, kept (the first of a label wins), its
  destination and title written to the buffer `own`, which is addressed from
  `edge`: how much of the text it took, or nil."
  [definitions ^bytes text own edge]
  (when-let [label (link/label-end text 0)]
    (when (== 58 (scan/byte-of text label))
      (when-let [[dest-start dest-end dest-after :as dest] (link/destination text (link/spnl text (inc label)))]
        (let [spaced (link/spnl text dest-after)
              title (when (> spaced dest-after) (link/title text spaced))
              ;; The title must end its line too; else it is no title.
              after-title (when title (line-end text (nth title 2)))
              [title end] (if after-title
                            [title after-title]
                            [nil (line-end text dest-after)])]
          (when end
            (let [key (normalize (String. ^bytes (java.util.Arrays/copyOfRange text 1 (dec label))))]
              (when-not (empty? key)
                (when-not (contains? @definitions key)
                  (let [write (fn [start stop]
                                (let [from (+ edge (.length own))]
                                  (entity/unescape text start stop own)
                                  [from (+ edge (.length own))]))]
                    (swap! definitions assoc key
                           {:dest (write dest-start dest-end)
                            :title (when title (let [[title-start title-end] title]
                                              (write title-start title-end)))})))
                end))))))))
