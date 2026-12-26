(ns jotdown.scan
  "What the parser asks of a byte or a character: its class, as CommonMark names
  them. The source is read as a UTF-8 byte array, and the scans that run over
  it are native regions: where a byte is, where a line ends, where the inline
  pass stops next.

  A character's class is Rust's (`char::is_whitespace` is Unicode's White_Space,
  not Java's, which leaves the no-break space out), so both parsers delimit
  alike."
  (:refer-clojure :exclude [find])
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [jolt.native :refer [native]]))

;; ---- Bytes ----------------------------------------------------------------

(defn is-space
  "A space or a tab."
  [b]
  (or (== b 32) (== b 9)))

(defn is-blank
  "A space, a tab or a line ending."
  [b]
  (or (== b 32) (== b 9) (== b 10) (== b 13) (== b 0x0b) (== b 0x0c)))

(defn is-ascii-punct
  [b]
  (or (<= 33 b 47) (<= 58 b 64) (<= 91 b 96) (<= 123 b 126)))

(defn is-ascii-alphanumeric
  [b]
  (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122)))

(defn is-ascii-alphabetic
  [b]
  (or (<= 65 b 90) (<= 97 b 122)))

(defn is-ascii-digit
  [b]
  (<= 48 b 57))

(defn is-ascii-uppercase
  [b]
  (<= 65 b 90))

(defn is-ascii-lowercase
  [b]
  (<= 97 b 122))

(defn is-ascii-hexdigit
  [b]
  (or (<= 48 b 57) (<= 65 b 70) (<= 97 b 102)))

(defn is-ascii-letter
  [b]
  (or (<= 65 b 90) (<= 97 b 122)))

(defn ascii-upper
  [b]
  (if (<= 97 b 122) (- b 32) b))

(defn ascii-lower
  [b]
  (if (<= 65 b 90) (+ b 32) b))

(defn digit-of
  "The value of the ASCII byte `b` in `radix`, or -1 when it is no digit of it."
  [b radix]
  (let [d (cond
            (<= 48 b 57) (- b 48)
            (<= 97 b 122) (+ 10 (- b 97))
            (<= 65 b 90) (+ 10 (- b 65))
            :else 99)]
    (if (< d radix) d -1)))

;; ---- Characters -----------------------------------------------------------

(def ^:private punct
  "Unicode's punctuation past ASCII (general categories P and S), as sorted
  ranges: first and last code point, a pair each."
  (let [ranges (edn/read-string (slurp (io/resource "jotdown/punct.edn")))]
    (long-array (mapcat identity ranges))))

(defn- punct?
  "Whether the code point is in a punctuation range, searched by halves."
  [^long code]
  (native ^:hold-gc [^long code ^longs punct]
    (loop [low 0 high (quot (alength punct) 2)]
      (if (< low high)
        (let [mid (quot (+ low high) 2)
              first (aget punct (* 2 mid))
              last (aget punct (+ 1 (* 2 mid)))]
          (cond
            (< code first) (recur low mid)
            (> code last) (recur (inc mid) high)
            :else true))
        false))))

(defn is-punct
  "Whether the character is punctuation: ASCII's, or Unicode's P and S."
  [ch]
  (let [code (int ch)]
    (if (< code 0x80)
      (is-ascii-punct code)
      (punct? code))))

(defn white-space?
  "Unicode's White_Space property, as Rust's `char::is_whitespace` reads it."
  [ch]
  (let [c (int ch)]
    (or (<= 9 c 13) (= c 0x20) (= c 0x85) (= c 0xa0) (= c 0x1680)
        (<= 0x2000 c 0x200a) (= c 0x2028) (= c 0x2029) (= c 0x202f) (= c 0x205f)
        (= c 0x3000))))

(defn is-whitespace
  "Unicode whitespace, as CommonMark has it: a space separator, a tab or a line
  ending, and none of the other controls."
  [ch]
  (let [c (int ch)]
    (or (case c (9 10 12 13) true false)
        (= c 0x20) (= c 0xa0) (= c 0x1680) (<= 0x2000 c 0x200a)
        (= c 0x2028) (= c 0x2029) (= c 0x202f) (= c 0x205f) (= c 0x3000))))

(defn alphabetic?
  "A letter, as a formula's word is counted: Unicode's letters and letter
  numbers (`Character/isAlphabetic`), and the combining marks that go with them,
  which is as close as the host comes to Unicode's `Alphabetic` property, Rust's
  `char::is_alphabetic`."
  [ch]
  (let [c (int ch)]
    (or (Character/isAlphabetic c)
        (let [type (Character/getType c)]
          (or (= Character/NON_SPACING_MARK type) (= Character/COMBINING_SPACING_MARK type))))))

(defn split-whitespace
  "`text` split where Rust's `str::split_whitespace` splits it: runs of
  White_Space code points, and nothing else."
  [^String text]
  (->> (partition-by white-space? text)
       (remove #(white-space? (first %)))
       (map #(apply str %))))

(defn is-wide-mark
  "Whether `ch` is a full-width or CJK punctuation mark, the full-width space, or
  one from `—` to `…`, the curly quotes among them, which Chinese and Japanese
  write too: a sentence there goes on with one right after an address. The npm
  package's `reBareLink` has the same marks."
  [ch]
  (let [c (int ch)]
    (or (<= 0x2014 c 0x2026) (<= 0x3000 c 0x3003) (<= 0x3008 c 0x3011)
        (<= 0x3014 c 0x301f) (<= 0xff01 c 0xff0f) (<= 0xff1a c 0xff20)
        (<= 0xff3b c 0xff40) (<= 0xff5b c 0xff65))))

(defn- continuation?
  "Whether the byte at `at` continues the character before it."
  [^bytes text at]
  (== 0x80 (bit-and (aget text at) 0xc0)))

(defn- six
  "The low six bits of the byte at `at`."
  [^bytes text at]
  (bit-and 0x3f (aget text at)))

(defn char-at
  "The character that starts at `at`: nil past the end, or on a byte that starts
  none."
  [^bytes text at]
  (when (and (<= 0 at) (< at (alength text)))
    (let [first (bit-and 0xff (aget text at))
          n (alength text)]
      (if (< first 0x80)
        (char first)
        (let [len (if (<= 0xc0 first 0xdf) 2 (if (<= 0xe0 first 0xef) 3 4))]
          (when (and (<= (+ at len) n)
                     (every? #(continuation? text (+ at %)) (range 1 len)))
            (let [body (fn [from] (reduce (fn [code j] (bit-or (bit-shift-left code 6) (six text (+ at j))))
                                          (bit-and first from)
                                          (range 1 len)))]
              (char (case len
                      2 (body 0x1f)
                      3 (body 0x0f)
                      (body 0x07))))))))))

(defn char-before
  "The character that ends right before `at`."
  [^bytes text at]
  (when (and (pos? at) (<= at (alength text)))
    (loop [start (dec at)]
      (if (and (pos? start) (== 0x80 (bit-and (aget text start) 0xc0)))
        (recur (dec start))
        (char-at text start)))))

(def closing
  "Closing brackets, quotes and marks of a sentence: the npm package's
  `flanking.ts` has the same."
  ")]},:;!?’”»…、。，．：；！？）］｝〉》」』】〕〗〙〛｠｣")

(def opening
  "Opening brackets and quotes."
  "([{‘“«（［｛〈《「『【〔〖〘〚｟｢")

(def closing-set
  "The marks no phrase begins with, as a set."
  (set closing))

(def opening-set
  "The marks no phrase ends with, as a set."
  (set opening))

(defn is-unspaced
  "Whether `outer`, a letter of Chinese, Japanese or Korean, parts a phrase as a
  space does where the phrase begins or ends with the mark `inner`: these
  languages put no space around a bold phrase. Not at a mark of `never`: one no
  phrase begins with (`closing`), or none ends with (`opening`)."
  [outer inner never]
  (let [o (int outer)]
    (and (or (<= 0x1100 o 0x11ff) (<= 0x3005 o 0x9fff) (<= 0xac00 o 0xd7ff)
             (<= 0xf900 o 0xfaff) (<= 0xff66 o 0xffdc) (<= 0x20000 o 0x3ffff))
         (not (never inner)))))

;; ---- Scans ---------------------------------------------------------------

(defn find
  "Where `byte` is in `text`, from `from` on, or -1."
  ^long [^bytes text ^long from ^long byte]
  (native [^bytes text ^long from ^long byte]
    (let [n (alength text)]
      (if (>= from n)
        -1
        (loop [i from]
          (if (< i n)
            (if (== (aget text i) byte)
              i
              (recur (inc i)))
            -1))))))

(defn find-until
  "Where `byte` is in `text` from `from` on and before `to`, or -1."
  ^long [^bytes text ^long from ^long to ^long byte]
  (native [^bytes text ^long from ^long to ^long byte]
    (let [to (min to (alength text))]
      (if (>= from to)
        -1
        (loop [i from]
          (if (< i to)
            (if (== (aget text i) byte)
              i
              (recur (inc i)))
            -1))))))

(defn line-end
  "Where the line that holds `text[from]` ends: at its `\\n` or `\\r`, or -1."
  ^long [^bytes text ^long from]
  (native [^bytes text ^long from]
    (let [n (alength text)]
      (loop [i from]
        (if (< i n)
          (let [c (aget text i)]
            (if (or (== c 10) (== c 13))
              i
              (recur (inc i))))
          -1)))))

(defn pack
  "Two offsets as one long, each one more than itself so that -1 is 0."
  ^long [^long a ^long b]
  (bit-or (inc a) (bit-shift-left (inc b) 32)))

(defn unpack
  "^longs `[a b]` from `pack`."
  [^long packed]
  [(dec (bit-and 0xffffffff packed)) (dec (unsigned-bit-shift-right packed 32))])

(defn line-end-and
  "Where that line ends, and where `byte` first is on it, packed by `pack`: the
  two in one pass, for a line that would be looked through for `byte` anyway."
  ^long [^bytes text ^long from ^long byte]
  (native [^bytes text ^long from ^long byte]
    (let [n (alength text)]
      (loop [i from]
        (if (< i n)
          (let [c (aget text i)]
            (if (== c byte)
              (let [end (loop [j (inc i)]
                          (if (< j n)
                            (let [d (aget text j)]
                              (if (or (== d 10) (== d 13))
                                j
                                (recur (inc j))))
                            -1))]
                (bit-or (inc end) (bit-shift-left (inc i) 32)))
              (if (or (== c 10) (== c 13))
                (bit-or (inc i) 0)
                (recur (inc i)))))
          (bit-or 0 0))))))

(defn- stop-table
  "^longs saying, for each byte, whether the inline pass stops at it."
  [marks]
  (let [table (long-array 256)]
    (doseq [b marks]
      (aset table (int b) 1))
    table))

(def ^:private plain-table (stop-table "\n\\`*_[]!<&"))
(def ^:private github-table (stop-table "\n\\`*_[]!<&~:w"))
(def ^:private math-table (stop-table "\n\\`*_[]!<&~:w$"))
(def ^:private widgets-table (stop-table "\n\\`*_[]!<&~:w${"))

(def stop-tables
  "The bytes the inline pass stops at, by what it reads beyond CommonMark."
  {:commonmark plain-table :github github-table :math math-table :widgets widgets-table})

(defn stop
  "Where the inline pass stops next, from `from` on: at a byte that can mean
  something there, or -1. A `w` starts `www.`, a colon ends a scheme before
  `//`, a `!` opens an image before its `[`: each is asked by what stands after
  it; every other stop is asked by its reader."
  ^long [^bytes text ^long from ^longs table]
  (native [^bytes text ^long from ^longs table]
    (let [n (alength text)]
      (loop [i from]
        (if (< i n)
          (let [c (aget text i)]
            (if (zero? (aget table (bit-and c 0xff)))
              (recur (inc i))
              (let [wants (if (== c 119) 119 (if (== c 58) 47 (if (== c 33) 91 0)))]
                (if (or (zero? wants)
                        (and (< (inc i) n) (== (aget text (inc i)) wants)))
                  i
                  (recur (inc i))))))
          -1)))))

(defn trimmed
  "`text` without the spaces, tabs and line endings at its two ends: where it
  starts and ends, packed by `pack`."
  ^long [^bytes text ^long start ^long end]
  (native [^bytes text ^long start ^long end]
    (let [start (loop [i start]
                  (if (and (< i end)
                           (let [c (aget text i)]
                             (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 0x0b) (== c 0x0c))))
                    (recur (inc i))
                    i))
          end (loop [i end]
                (if (and (> i start)
                         (let [c (aget text (dec i))]
                           (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 0x0b) (== c 0x0c))))
                  (recur (dec i))
                  i))]
      (bit-or (inc start) (bit-shift-left (inc end) 32)))))

(defn run-at
  "How many of `mark` there are at `at`."
  [^bytes text at mark]
  (let [n (alength text)]
    (loop [i at]
      (if (and (< i n) (== (aget text i) mark))
        (recur (inc i))
        (- i at)))))

(defn starts-with?
  "Whether `text` holds `mark` (a byte array) at `at`."
  [^bytes text at ^bytes mark]
  (let [n (alength mark)]
    (and (<= (+ at n) (alength text))
         (loop [j 0]
           (if (< j n)
             (when (== (aget text (+ at j)) (aget mark j))
               (recur (inc j)))
             true)))))

(defn byte-of
  "The byte at `at`, or 0 past the end: a NUL in the text itself is no marker of
  any block, so it reads as the text it is."
  [^bytes text at]
  (if (< at (alength text)) (aget text at) 0))
