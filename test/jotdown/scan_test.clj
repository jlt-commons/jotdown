(ns jotdown.scan-test
  (:require [clojure.test :refer [deftest is]]
            [jotdown.scan :as scan]))

(defn- bytes-of
  "A byte array of `values`, each narrowed to a byte as a byte array holds it."
  [values]
  (let [a (byte-array (count values))]
    (dotimes [i (count values)]
      (aset a i (nth values i)))
    a))

(deftest punctuation-is-unicodes-p-and-s
  (doseq [ch [\! \~ \u00a3 \u20ac \u00ab \u2014 \u3001 (char 0x1f600) \u2192]]
    (is (scan/is-punct ch) (str ch)))
  (doseq [ch [\a \1 \space \u00e9 \u044f \u65e5 \u0301 \u00a0]]
    (is (not (scan/is-punct ch)) (pr-str ch))))

(deftest whitespace-is-separators-and-line-ends
  (doseq [ch [\space \tab \newline \u00a0 \u2003]]
    (is (scan/is-whitespace ch) (pr-str ch)))
  (is (and (not (scan/is-whitespace \a)) (not (scan/is-whitespace \u200b)))))

(deftest characters-are-read-at-both-sides-of-a-place
  (let [text (.getBytes "aé€😀")]
    (is (= \a (scan/char-at text 0)))
    (is (= \é (scan/char-at text 1)))
    (is (= \é (scan/char-before text 3)))
    (is (= \€ (scan/char-before text 6)))
    (is (= \😀 (scan/char-at text 6)))
    (is (nil? (scan/char-before text 0)))
    (is (nil? (scan/char-at text (alength text))))))

(deftest a-byte-is-found-wherever-it-is
  ;; Every length around the 32 and 8 bytes a look takes, the byte at every place in it.
  (doseq [len (range 100)
          place (range len)
          :let [text (byte-array (repeat len (byte 97)))]]
    (aset text place (int \>))
    (doseq [from (range (inc place))]
      (is (= place (scan/find text from (int \>))) (str len " " place " " from)))
    (is (= -1 (scan/find text (inc place) (int \>)))))
  (is (= -1 (scan/find (byte-array 0) 0 (int \>))))
  (is (= -1 (scan/find (.getBytes "abc") 9 (int \>)))))

(deftest a-line-ends-at-its-line-feed-or-carriage-return-and-not-at-a-tab
  (doseq [len (range 100)
          place (range len)
          ending [10 13]
          ;; Tabs, and bytes with their top bit set, stand around it: neither ends a line.
          :let [text (bytes-of (map (fn [at] (nth [9 97 0xc3 0x0e] (mod at 4)))
                                     (range len)))]]
    (aset text place ending)
    (is (= place (scan/line-end text 0)) (str len " " place))
    (is (= -1 (scan/line-end text (inc place))))))

(deftest the-inline-pass-stops-at-what-can-mean-something
  ;; Every stop, at every place of a text of every length, among bytes that are none:
  ;; letters, a `^` (which the look at sixteen bytes takes for one), bytes with their
  ;; top bit set, and a `$` where formulas are not read.
  (let [marks (map #(.getBytes ^String %) ["\n" "\\" "`" "*" "_" "[" "]" "![" "<" "&" "~" "://" "ww" "$"])]
    (doseq [[reads count] [[:commonmark 10] [:github 13] [:math 14]]
            :let [dollar (if (= 14 count) 97 36)]
            len (range 80)
            :let [plain (bytes-of (map (fn [at] (nth [97 94 0xd0 59 32 dollar] (mod at 6)))
                                       (range len)))]]
      (is (= -1 (scan/stop plain 0 (scan/stop-tables reads))) (str len))
      (doseq [place (range len)
              mark (take count marks)
              :when (<= (+ place (alength mark)) len)
              :let [text (byte-array plain)]]
        (System/arraycopy mark 0 text place (alength mark))
        (is (= place (scan/stop text 0 (scan/stop-tables reads))) (str len " " place " " (vec mark)))
        (is (= place (scan/stop text place (scan/stop-tables reads))))))))

(deftest a-lines-end-and-its-first-angle-are-found-in-one-pass-as-in-two
  (doseq [len (range 80) end (range (inc len)) angle (range (inc len))
          ;; Tabs and bytes with their top bit set stand around the two.
          :let [text (bytes-of (map (fn [at] (nth [9 97 0xc3 45] (mod at 4)))
                                     (range len)))]]
    (when (< end len) (aset text end 10))
    (when (< angle len) (aset text angle (int \>)))
    (let [line (scan/line-end text 0)
          found (scan/find text 0 (int \>))
          first (if (and (>= found 0) (or (< line 0) (< found line))) found -1)]
      (is (= [line first] (scan/unpack (scan/line-end-and text 0 (int \>))))
          (str len " " end " " angle)))))
