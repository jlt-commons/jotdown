(ns jotdown.entity
  "Character references (`&amp;`, `&#35;`, `&#x22;`) and backslash escapes,
  decoded.

  The named references are a table of data (`resources/jotdown/entities.txt`,
  every name with its code points, as flowdown's crate reads it), searched as
  it is. The few a model writes are known without it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [jotdown.scan :as scan]
            [jotdown.tree :as tree]
            [jolt.native :refer [native defnative]])
  (:import [java.util Arrays]))

(def ^:private table
  "Every named reference by its name: the code points it stands for."
  (into {}
        (map (fn [line]
               (let [[name & points] (str/split line #" ")]
                 [name (mapv #(Long/parseLong % 16) points)])))
        (str/split-lines (slurp (io/resource "jotdown/entities.txt")))))

(defn- push-point
  "The code point written to `out` as a character: the replacement character
  where it is none, or a NUL."
  [^long code ^jotdown.tree.Buffer out]
  (if (and (pos? code) (< code 0x80))
    (.append-byte out code)
    (.append-char out (if (or (zero? code) (> code 0x10ffff) (<= 0xd800 code 0xdfff)) 0xfffd code))))

(defn- number
  "A number's digits from `at`, in `radix`, at most `most` of them: its value and
  where it ends, past its `;`."
  [^bytes text ^long at radix most]
  (let [n (alength text)]
    (loop [end at value 0]
      (if (and (< end n) (not= -1 (scan/digit-of (aget text end) radix)))
        (let [value (+ (* value radix) (scan/digit-of (aget text end) radix))]
          (if (> (inc (- end at)) most)
            nil
            (recur (inc end) value)))
        (when (and (> end at) (== 59 (scan/byte-of text end)))
          [value (inc end)])))))

(defn- common
  "The few a model writes, known without the table: the character, or nil."
  [^bytes text ^long from ^long to]
  (let [len (- to from)]
    (case len
      2 (cond (and (== 108 (aget text from)) (== 116 (aget text (+ from 1)))) 60    ; lt
             (and (== 103 (aget text from)) (== 116 (aget text (+ from 1)))) 62    ; gt
             :else nil)
      3 (if (and (== 97 (aget text from)) (== 109 (aget text (+ from 1))) (== 112 (aget text (+ from 2))))
          38 nil)                                                                     ; amp
      4 (cond (and (== 113 (aget text from)) (== 117 (aget text (+ from 1)))
                   (== 111 (aget text (+ from 2))) (== 116 (aget text (+ from 3))))
              34                                                                      ; quot
            (and (== 110 (aget text from)) (== 98 (aget text (+ from 1)))
                 (== 115 (aget text (+ from 2))) (== 112 (aget text (+ from 3))))
              0xa0                                                                    ; nbsp
            :else nil)
      nil)))

(defn entity
  "The reference that starts at `text[at]` (an `&`), decoded onto the buffer
  `out`: where it ends, or nil when it is none."
  [^bytes text ^long at ^jotdown.tree.Buffer out]
  (if (== 35 (scan/byte-of text (inc at)))
    (let [hex (let [c (scan/byte-of text (+ at 2))] (or (== c 120) (== c 88)))
          [code end] (if hex
                       (number text (+ at 3) 16 6)
                       (number text (+ at 2) 10 7))]
      (when end
        (push-point code out)
        end))
    (let [end (loop [i (inc at)]
                (if (and (< i (alength text)) (scan/is-ascii-alphanumeric (aget text i)))
                  (recur (inc i))
                  i))]
      (when (and (> end (inc at)) (== 59 (scan/byte-of text end)))
        (if-let [known (common text (inc at) end)]
          (do (if (< known 0x80)
                (.append-byte out known)
                (.append-char out known))
              (inc end))
          (when-let [points (table (String. ^bytes (Arrays/copyOfRange text (inc at) end)))]
            (doseq [code points]
              (push-point code out))
            (inc end)))))))

(defn escaped "Whether `text` from `start` to `end` holds anything `unescape` would change."
  [^bytes text ^long start ^long end]
  (native ^:hold-gc [^bytes text ^long start ^long end]
    (loop [i start]
      (if (< i end)
        (let [c (aget text i)]
          (if (or (== c 92) (== c 38))
            true
            (recur (inc i))))
        false))))

(defn unescape
  "`text` from `start` to `end`, with its backslash escapes and its references
  decoded, onto the buffer `out`."
  [^bytes text ^long start ^long end ^jotdown.tree.Buffer out]
  (loop [from start at start]
    (if (< at end)
      (let [c (aget text at)]
        (cond
          (and (== c 92) (< (inc at) end) (scan/is-ascii-punct (aget text (inc at))))
          (do (.append-bytes out text from at)
              (recur (inc at) (+ at 2)))
          (== c 38)
          ;; What is before the reference first: a reference that is none writes nothing.
          (let [kept (.length out)]
            (.append-bytes out text from at)
            (if-let [stop (entity text at out)]
              (recur stop stop)
              (do (.truncate out kept)
                  (recur from (inc at)))))
          :else (recur from (inc at))))
      (.append-bytes out text from end)))
  out)
