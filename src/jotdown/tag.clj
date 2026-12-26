(ns jotdown.tag
  "HTML as CommonMark reads it inside a line: a tag, a comment, an instruction,
  a declaration, a CDATA section. Nothing is checked beyond its shape."
  (:refer-clojure :exclude [tag])
  (:require [jotdown.scan :as scan]))

(defn- blanks
  "Past the blanks from `at` on, up to `end`."
  [^bytes text ^long at ^long end]
  (loop [i at]
    (if (and (< i end) (scan/is-blank (aget text i)))
      (recur (inc i))
      i)))

(defn- name-end
  "A tag's name from `at`, up to `end`: where it ends, or nil."
  [^bytes text ^long at ^long end]
  (when (and (< at end) (scan/is-ascii-alphabetic (aget text at)))
    (loop [i (inc at)]
      (if (and (< i end)
               (let [c (aget text i)]
                 (or (scan/is-ascii-alphanumeric c) (== c 45))))
        (recur (inc i))
        i))))

(defn- value-end
  "An attribute's value from `at`, up to `end`: where it ends, or nil."
  [^bytes text ^long at ^long end]
  (let [n end]
    (when (< at n)
      (let [first (aget text at)]
        (if (or (== first 34) (== first 39))
          (loop [i (inc at)]
            (cond
              (>= i n) nil
              (== (aget text i) first) (inc i)
              :else (recur (inc i))))
          (let [end (loop [i at]
                      (if (and (< i n)
                               (let [c (aget text i)]
                                 (and (not (scan/is-blank c))
                                      (not (or (== c 34) (== c 39) (== c 61) (== c 60) (== c 62) (== c 96))))))
                        (recur (inc i))
                        i))]
            (when (> end at) end)))))))

(defn- attributes-end
  "The attributes from `at`, each after whitespace, up to `end`: where the last
  one ends."
  [^bytes text ^long at ^long end]
  (loop [at at]
    (let [start (blanks text at end)
          named (and (< start end)
                     (let [c (aget text start)]
                       (or (scan/is-ascii-alphabetic c) (== c 95) (== c 58))))]
      (if (or (== start at) (not named))
        at
        (let [name-end (loop [i (inc start)]
                         (if (and (< i end)
                                  (let [c (aget text i)]
                                    (or (scan/is-ascii-alphanumeric c) (== c 95) (== c 46) (== c 58) (== c 45))))
                           (recur (inc i))
                           i))
              equals (blanks text name-end end)]
          (if (and (< equals end) (== 61 (aget text equals)))
            (if-let [after (value-end text (blanks text (inc equals) end) end)]
              (recur after)
              at)
            (recur name-end)))))))

(defn tag
  "The open or closing tag that starts at `text[at]` (a `<`), read up to `end`:
  where it ends, or nil."
  [^bytes text ^long at ^long bound]
  (let [closing (and (< (inc at) bound) (== 47 (aget text (inc at))))]
    (when-let [end (name-end text (+ at (if closing 2 1)) bound)]
      (let [end (if closing end (attributes-end text end bound))
            end (blanks text end bound)
            end (if (and (not closing) (< end bound) (== 47 (aget text end)))
                  (inc end)
                  end)]
        (when (and (< end bound) (== 62 (aget text end)))
          (inc end))))))

(defn- seek
  "Where the first `pattern` in `text`, from `from` on and before `bound`, ends,
  or nil."
  [^bytes text ^long from ^long bound ^bytes pattern]
  (let [first (aget pattern 0)
        len (alength pattern)]
    (loop [from from]
      (let [found (scan/find-until text from bound first)]
        (if (< found 0)
          nil
          (if (scan/starts-with? text found pattern)
            (+ found len)
            (recur (inc found))))))))

(def ^:private whole-comment (.getBytes "!-->"))
(def ^:private whole-comment-long (.getBytes "!--->"))
(def ^:private open-comment (.getBytes "!--"))
(def ^:private close-comment (.getBytes "-->"))
(def ^:private open-instruction (.getBytes "?"))
(def ^:private close-instruction (.getBytes "?>"))
(def ^:private open-cdata (.getBytes "![CDATA["))
(def ^:private close-cdata (.getBytes "]]>"))
(def ^:private greater (.getBytes ">"))

(defn html
  "The HTML that starts at `text[at]` (a `<`), read up to `end`: where it ends,
  or nil."
  [^bytes text ^long at ^long end]
  (when (< (inc at) end)
    (cond
      (scan/starts-with? text (inc at) whole-comment) (+ at 5)
      (scan/starts-with? text (inc at) whole-comment-long) (+ at 6)
      (scan/starts-with? text (inc at) open-comment) (seek text (+ at 4) end close-comment)
      (scan/starts-with? text (inc at) open-instruction) (seek text (+ at 2) end close-instruction)
      (scan/starts-with? text (inc at) open-cdata) (seek text (+ at 9) end close-cdata)
      (and (== 33 (aget text (inc at)))
           (< (+ at 2) end)
           (scan/is-ascii-alphabetic (aget text (+ at 2))))
      (seek text (+ at 2) end greater)
      :else (tag text at end))))
