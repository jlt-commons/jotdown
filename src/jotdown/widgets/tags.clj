(ns jotdown.widgets.tags
  "The text of components and of blocks of logic: how far a component reaches
  (its tags of its own name counted, quotes and expressions skipped, a fenced
  code block it holds read as code), where its opening tag ends, and the lines
  that open, part and close a block of logic."
  (:require [clojure.string :as str]
            [jotdown.scan :as scan])
  (:import [java.util Arrays]))

(declare closing-brace assignment-at)

(def deepest
  "The deepest a component holds components of its own name: past it, the tags
  are text."
  32)

(def ^:private empty-names
  "flowdown's primitives that hold nothing: each ends where its tag ends, `/>` or
  not, so one a model leaves unclosed never takes the text after it."
  (set (str/split "state let divider metric progress chart slider input switch textarea" #" ")))

(defn- ascii-whitespace?
  "Rust's `u8::is_ascii_whitespace`: space, tab, line feed, form feed, return."
  [^long c]
  (or (== c 32) (== c 9) (== c 10) (== c 12) (== c 13)))

(defn- ascii-space?
  [^long c]
  (or (== c 32) (== c 9)))

(defn- trim-start
  "Where the line's text starts, past its ASCII whitespace."
  [^bytes line ^long start ^long end]
  (loop [i start]
    (if (and (< i end) (ascii-whitespace? (aget line i)))
      (recur (inc i))
      i)))

(defn- trim-end
  [^bytes line ^long start ^long end]
  (loop [i end]
    (if (and (> i start) (ascii-whitespace? (aget line (dec i))))
      (recur (dec i))
      i)))

(defn named?
  "Whether `text` holds `name` (bytes) at `at`, a tag's name ending after it."
  [^bytes text ^long at ^bytes name ^long n]
  (and (<= (+ at (alength name)) n)
       (loop [j 0]
         (if (< j (alength name))
           (when (== (aget text (+ at j)) (aget name j))
             (recur (inc j)))
           true))
       (let [c (if (< (+ at (alength name)) n) (aget text (+ at (alength name))) 0)]
         (or (>= (+ at (alength name)) n)
             (ascii-whitespace? c)
             (== c 47)
             (== c 62)))))

;; How far a component has been read, line by line. `tag` is 0 outside a tag, 1
;; in an opening one, 2 in a closing one; `last` the last byte of the tag read
;; so far that is no blank, `/` before `>` closing it.
(deftype Scan [^bytes name ^:unsynchronized-mutable ^long depth ^:unsynchronized-mutable ^long tag
               ^:unsynchronized-mutable ^long braces ^:unsynchronized-mutable ^long quote
               ^:unsynchronized-mutable ^long last ^:unsynchronized-mutable ^long fence
               ^:unsynchronized-mutable ^long fence-len ^:unsynchronized-mutable ^long length
               ^:unsynchronized-mutable ^long empty]
  Object
  (name-bytes [this] name))

(defn scan-of
  "A reader of the component `name`: `empty` says it holds nothing, so it ends
  where its tag ends."
  [^String name]
  (let [bytes (.getBytes name)]
    (Scan. bytes 0 0 0 0 0 0 0 (alength bytes) (if (contains? empty-names name) 1 0))))

(defn holds-nothing?
  "Whether the component holds nothing: it ends where its tag ends, `/>` or not."
  [^Scan scan]
  (not (zero? (.empty scan))))

(defn in-fence
  "Whether `line` is code of a fenced block the component holds, its fences
  included: a `<card>` in a code block opens no card. A tag still being written
  is no code."
  [^Scan scan ^bytes line ^long start ^long end]
  (if (not (zero? (.tag scan)))
    false
    (let [text-start (trim-start line start end)
          first (if (< text-start end) (aget line text-start) 0)
          mark (if (or (== first 96) (== first 126)) first 0)
          run (if (zero? mark) 0 (loop [i text-start] (if (and (< i end) (== (aget line i) mark)) (recur (inc i)) (- i text-start))))
          rest-start (+ text-start run)]
      (if (not (zero? (.fence scan)))
        (do (when (and (== mark (.fence scan)) (>= run (.fence-len scan))
                       (== rest-start (trim-end line rest-start end)))
              (set! (.fence scan) 0))
            true)
        (if (or (zero? mark) (< run 3))
          false
          (if (and (== mark 96) (>= (scan/find-until line rest-start end 96) 0))
            false
            (do (set! (.fence scan) mark)
                (set! (.fence-len scan) run)
                true)))))))

(def ^:private let-name (.getBytes "let"))

(defn line
  "One line of the component read, from `start` to `end`: where its outermost
  tag closed on it (after the `>`), or nil."
  [^Scan scan ^bytes line ^long start ^long end]
  (let [name (.name-bytes scan)
        name-length (alength name)
        is-let (and (== 3 name-length) (scan/starts-with? name 0 let-name))]
    (loop [at start]
      (if (< at end)
        (let [byte (aget line at)
              at (inc at)]
          (if (zero? (.tag scan))
            (cond
              (and (== byte 60) (named? line at name end))
              ;; `<let name = expression />` ends at its `/>`, or with its line before that.
              (if (and (not (zero? (.empty scan))) is-let)
                (if-let [[stop _] (assignment-at line (dec at) end)]
                  stop
                  (do (set! (.tag scan) 1) (set! (.last scan) 0) (recur (+ at name-length))))
                (do (set! (.tag scan) 1) (set! (.last scan) 0) (recur (+ at name-length))))
              (and (== byte 60) (== 47 (scan/byte-of line at)) (named? line (inc at) name end))
              (do (set! (.tag scan) 2) (recur (+ at name-length 1)))
              :else (recur at))
            ;; Inside a tag.
            (if (not (zero? (.quote scan)))
              (do (when (== byte (.quote scan)) (set! (.quote scan) 0))
                  (recur at))
              (cond
                (and (or (== byte 34) (== byte 39)) (zero? (.braces scan)))
                (do (set! (.quote scan) byte) (recur at))
                (== byte 123) (do (set! (.braces scan) (inc (.braces scan))) (recur at))
                (== byte 125) (do (set! (.braces scan) (max 0 (dec (.braces scan)))) (recur at))
                (and (== byte 62) (zero? (.braces scan)))
                (do (if (== 2 (.tag scan))
                     (set! (.depth scan) (max 0 (dec (.depth scan))))
                     (when (not= 47 (.last scan))
                       (set! (.depth scan) (min (inc (.depth scan)) deepest))))
                    (set! (.tag scan) 0)
                    (if (zero? (.depth scan)) at (recur at)))
                :else (do (when (not (or (== byte 32) (== byte 9))) (set! (.last scan) byte))
                          (recur at))))))
        ;; What holds nothing, its tag written without `/>`, ends with the line its tag ends on.
        (when (and (not (zero? (.empty scan))) (zero? (.tag scan)) (pos? (.depth scan)))
          end)))))

(defn- assignment-at
  "A tag read as an assignment, `<let name = expression />`: where it ends and,
  once its `/>` came, its name and expression."
  [^bytes text ^long from ^long n]
  (let [blanks (fn [at] (loop [i at] (if (and (< i n) (ascii-space? (aget text i))) (recur (inc i)) i)))
        tag (blanks from)
        first (blanks (+ tag 4))
        word (fn [^long c] (or (scan/is-ascii-alphanumeric c) (== c 95) (== c 36)))
        last (loop [i first] (if (and (< i n) (word (aget text i))) (recur (inc i)) i))
        equals (blanks last)
        value (blanks (inc equals))
        named (and (> last first) (> first (+ tag 4)) (not (scan/is-ascii-digit (scan/byte-of text first))))
        taught (and (== value (inc last)) (== 123 (scan/byte-of text value)))]
    (if (or (not (scan/starts-with? text tag (.getBytes "<let")))
            (not= 61 (scan/byte-of text equals))
            (not named)
            taught)
      nil
      (let [line (loop [i value] (if (and (< i n) (not= 10 (aget text i))) (recur (inc i)) i))
            stop (if (< line n) line n)]
        (loop [at value]
          (if (< at stop)
            (let [c (aget text at)]
              (cond
                (or (== c 34) (== c 39) (== c 96))
                (let [close (loop [j (inc at)] (if (and (< j stop) (not= (aget text j) c)) (recur (inc j)) j))]
                  (if (< close stop) (recur (inc close)) [stop nil]))
                (and (== c 47) (== 62 (scan/byte-of text (inc at))))
                (let [expr-start (trim-start text value at)
                      expr-end (trim-end text value at)
                      braced (and (< expr-start expr-end) (== 123 (aget text expr-start))
                                  (some-> (closing-brace text expr-start expr-end) (= (dec expr-end))))
                      inner-start (if braced (inc expr-start) expr-start)
                      inner-end (if braced (dec expr-end) expr-end)
                      inner-start (trim-start text inner-start inner-end)
                      inner-end (trim-end text inner-start inner-end)]
                  [(+ at 2) [[first last] [inner-start inner-end]]])
                :else (recur (inc at))))
            [stop nil]))))))

(defn assignment
  "`<let name = expression />` at `from`: where the tag ends (after the `/>`, or
  the line's end while that has not come), and once the `/>` came, the name and
  the expression, as `[start end]` cuts of `text`."
  [^bytes text ^long from]
  (assignment-at text from (alength text)))

(defn opener
  "The name a text opens a component of `names` with, when it starts with one's
  tag."
  [^bytes text names]
  (let [n (alength text)]
    (when (and (< 0 n) (== 60 (aget text 0)))
      (let [len (loop [i 1]
                  (if (and (< i n)
                           (let [c (aget text i)]
                             (or (scan/is-ascii-lowercase c) (scan/is-ascii-digit c) (== c 45))))
                    (recur (inc i))
                    i))]
        (when (and (> len 1) (scan/is-ascii-lowercase (aget text 1)))
          (let [name (String. ^bytes (Arrays/copyOfRange text 1 len))]
            (when (some #(and (= % name) (named? text 1 (.getBytes ^String %) n)) names)
              name)))))))

(defn closing-brace
  "Where the `{` at `start` closes, strings skipped."
  [^bytes text ^long start ^long end]
  (loop [at start depth 0]
    (if (< at end)
      (let [c (aget text at)]
        (cond
          (or (== c 34) (== c 39) (== c 96))
          (let [close (loop [j (inc at)] (if (and (< j end) (not= (aget text j) c)) (recur (inc j)) j))]
            (when (< close end) (recur (inc close) depth)))
          (== c 123) (recur (inc at) (inc depth))
          (== c 125) (let [depth (max 0 (dec depth))]
                       (if (zero? depth) at (recur (inc at) depth)))
          :else (recur (inc at) depth)))
      nil)))

(defn opening-tag
  "Where the opening tag in `text` ends (after its `>`), and whether it closes
  itself (`/>`): `[end alone]`, or nil while its `>` has not come. Quotes and
  braces are skipped: `value={a > b}` ends nothing."
  [^bytes text ^long start ^long end]
  (let [lt (scan/find text start 60)]
    (when (>= lt 0)
      (loop [at (inc lt) last 0]
        (if (< at end)
          (let [c (aget text at)]
            (cond
              (or (== c 34) (== c 39))
              (let [close (loop [j (inc at)] (if (and (< j end) (not= (aget text j) c)) (recur (inc j)) j))]
                (when (< close end) (recur (inc close) c)))
              (== c 123) (when-let [close (closing-brace text at end)] (recur (inc close) c))
              (== c 62) [(inc at) (== last 47)]
              :else (recur (inc at) (if (ascii-whitespace? c) last c))))
          nil)))))

(defn logic-open
  "A line that opens a block of logic, `{#each …}` or `{#if …}` alone on it with
  its braces closing at its end: where its kind's word is, and its head, as
  `[[word-start word-end] [head-start head-end]]`."
  [^bytes line ^long start ^long end]
  (let [lead (trim-start line start end)
        text-start lead
        text-end (trim-end line text-start end)
        each (scan/starts-with? line text-start (.getBytes "{#each"))
        marked (or each (scan/starts-with? line text-start (.getBytes "{#if")))
        word (if each 4 2)
        spaced (and (< (+ text-start 2 word) text-end)
                    (ascii-whitespace? (aget line (+ text-start 2 word))))]
    (when (and marked spaced)
      (when-let [close (closing-brace line text-start text-end)]
        (when (= (inc close) text-end)
          (let [head-start (+ text-start 2 word)
                head-end (dec text-end)
                head-start (trim-start line head-start head-end)
                head-end (trim-end line head-start head-end)]
            [[(+ lead 2) (+ lead 2 word)] [head-start head-end]]))))))

(defn logic-line
  "How a line moves the depth of blocks of logic, and whether it is an
  `{:else}`: `[delta else?]`."
  [^bytes line ^long start ^long end]
  (let [text-start (trim-start line start end)
        text-end (trim-end line text-start end)]
    (cond
      (logic-open line start end) [1 false]
      (or (and (= (- text-end text-start) 7) (scan/starts-with? line text-start (.getBytes "{/each}")))
          (and (= (- text-end text-start) 5) (scan/starts-with? line text-start (.getBytes "{/if}"))))
      [-1 false]
      :else [0 (and (= (- text-end text-start) 7) (scan/starts-with? line text-start (.getBytes "{:else}")))])))

(defn- line-indent
  [^String line]
  (loop [i 0]
    (if (and (< i (.length line)) (or (= \space (.charAt line i)) (= \tab (.charAt line i))))
      (recur (inc i))
      i)))

(defn dedent
  "The lines of `text` with their common indentation taken off: models indent
  what a tag holds."
  [^String text]
  (let [lines (str/split text #"\n")
        common (reduce (fn [m line] (if (every? scan/white-space? line) m (min m (line-indent line))))
                       999999999 lines)]
    (if (zero? common)
      text
      (str/join "\n" (map #(subs % (min common (.length %))) lines)))))
