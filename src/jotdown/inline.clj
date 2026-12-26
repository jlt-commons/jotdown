(ns jotdown.inline
  "The inline pass: a block's text read into its inlines, by the algorithm of the
  CommonMark specification. The text is scanned once, stopping only at the
  characters that can mean something; emphasis is settled from a stack of
  delimiter runs, a link from a stack of brackets.

  A block's text is cut into a byte array of its own for the pass, as the Rust
  crate reads a `&str` slice of it; the spans the pass makes are addressed back
  into the document from `base`. The pass's state is an `Inline`: where it is
  in the text are `^long` fields, which read as fast as locals; what it shares
  (the document, the definitions, the stacks) is reached through methods."
  (:refer-clojure :exclude [read])
  (:require [clojure.string :as str]
            [jotdown.blocks.table :as table]
            [jotdown.entity :as entity]
            [jotdown.formula :as formula]
            [jotdown.forms :as forms]
            [jotdown.inline.auto :as auto]
            [jotdown.inline.dollars :as dollars]
            [jotdown.link :as link]
            [jotdown.notes :as notes]
            [jotdown.refs :as refs]
            [jotdown.scan :as scan]
            [jotdown.tag :as tag]
            [jotdown.tree :as tree]
            [jotdown.widgets.tags :as wtags])
  (:import [java.util Arrays]))

;; ---- Stacks ----------------------------------------------------------------

;; A run of backticks this long or longer opens nothing, as in cmark.
(def runs-max 80)

;; No delimiter: the bottom of the stack, the end of its list.
(def ^:private no -1)

;; A delimiter run's slots: the text node that holds what is left of it, its
;; mark, how many of the run are not yet used, whether it can open and close,
;; and its neighbours on the stack. Its length when read is kept too.
(def ^:private d-node 0)
(def ^:private d-mark 1)
(def ^:private d-count 2)
(def ^:private d-first 3)
(def ^:private d-opens 4)
(def ^:private d-closes 5)
(def ^:private d-prev 6)
(def ^:private d-next 7)
(def ^:private d-size 8)

;; A bracket's slots: the text node of the `[` or `![`, whether it is an image's,
;; the delimiter on top of the stack as it was read, where the text after it
;; starts, and whether another bracket was opened after it.
(def ^:private b-node 0)
(def ^:private b-image 1)
(def ^:private b-delim 2)
(def ^:private b-at 3)
(def ^:private b-followed 4)
(def ^:private b-size 5)

(def ^:private stack-room
  "Room in a stack the first time it is used: a block's inlines seldom nest
  deeper."
  16)

(deftype Stacks [^:unsynchronized-mutable ^longs delims ^:unsynchronized-mutable ^long delim-count
                 ^:unsynchronized-mutable ^longs brackets ^:unsynchronized-mutable ^long bracket-count
                 ^:unsynchronized-mutable ^long spent ^:unsynchronized-mutable ^long live
                 ^longs ticks ^longs dollars]
  Object
  (delims-array [this] delims)
  (brackets-array [this] brackets)
  (ticks-array [this] ticks)
  (dollars-array [this] dollars))

(defn stacks
  "The stacks one block's inlines are read with, kept from block to block."
  []
  (Stacks. (long-array 0) 0 (long-array 0) 0 0 0 (long-array runs-max) (long-array runs-max)))

(defn- d
  [^longs delims at slot]
  (aget delims (+ (* at d-size) slot)))

(defn- d!
  [^longs delims at slot value]
  (aset delims (+ (* at d-size) slot) value))

(defn- br
  [^longs brackets at slot]
  (aget brackets (+ (* at b-size) slot)))

(defn- br!
  [^longs brackets at slot value]
  (aset brackets (+ (* at b-size) slot) value))

(defn- clear-brackets!
  [^Stacks s]
  (set! (.bracket-count s) 0)
  (set! (.spent s) 0)
  (set! (.live s) 0))

;; ---- The pass's state --------------------------------------------------------

;; How far one mark's runs are known in a text: not looked at, some seen, or all
;; to its end.
(def ^:private runs-unread 0)
(def ^:private runs-some 1)
(def ^:private runs-all 2)

;; What is read beyond CommonMark, so the bytes the pass stops at.
(def ^:private marks-commonmark 0)
(def ^:private marks-github 1)
(def ^:private marks-math 2)
(def ^:private marks-widgets 3)

;; Room for these beside what a text is reckoned to take, and how few left ask
;; for more.
(def ^:private slack 32)
(def ^:private spare 8)
;; The most nodes `fit` reckons a byte still to read may make.
(def ^:private most 2)

(def ^:private t-text (tree/kind-tags :text))
(def ^:private t-paragraph (tree/kind-tags :paragraph))
(def ^:private t-heading (tree/kind-tags :heading))
(def ^:private t-item (tree/kind-tags :item))
(def ^:private t-quote (tree/kind-tags :quote))
(def ^:private t-row (tree/kind-tags :row))
(def ^:private t-footnote (tree/kind-tags :footnote))

;; How far reading is: what `fit` reckons the nodes still to come from.
(deftype Pace [^:unsynchronized-mutable ^long blocks
               ^:unsynchronized-mutable ^long total
               ^:unsynchronized-mutable ^long read])

(deftype Inline [doc refs notes ^Stacks stacks ^bytes text ^long base ^long edge ^long parent
                 ^longs table pace widgets
                 ^:unsynchronized-mutable ^long marks
                 ^:unsynchronized-mutable ^long pos
                 ^:unsynchronized-mutable ^long from
                 ^:unsynchronized-mutable ^long runs
                 ^:unsynchronized-mutable ^long dollar-runs
                 ^:unsynchronized-mutable ^long no-single
                 ^:unsynchronized-mutable ^long note-stop
                 ^:unsynchronized-mutable ^long apart
                 ^:unsynchronized-mutable ^long depth
                 ^:unsynchronized-mutable ^long spans]
  Object
  (document [this] doc)
  (definitions [this] refs)
  (footnotes [this] notes)
  (stack [this] stacks)
  (source [this] text)
  (pace [this] pace)
  (widgets [this] widgets)
  (stops [this] table))

(declare process run paragraph row blocks-in text-in
         bracketed math delims code note color open value close angle bare
         reference line-break backslash noted single merge-texts component nested look)

;; ---- Reading the text --------------------------------------------------------

(defn- fit
  "Room for the nodes still to come, by how many the text read so far took: prose
  and a text full of marks each get about what they need, in a few moves of the
  nodes, where doubling them would take up to twice that.

  However few bytes were read, the rest is reckoned at no more than `most` nodes
  a byte: a guess from a short start (one byte, and a node already made for it)
  would otherwise ask room for the whole text at thousands of nodes a byte."
  [in]
  (let [doc (.document in)
        pace (.pace in)
        read (max 0 (+ (.read pace) (.pos in)))
        made (max 0 (- (.node-count doc) (.blocks pace)))
        left (max 0 (- (.total pace) read))
        rest (min (quot (max 0 (* made left)) (max read 1)) (* left most))]
    (.reserve-exact doc (+ rest (quot rest 8) (quot made 4) slack))))

(defn- room
  "Room for the few nodes a stop may make, asked before each."
  [in]
  (when (< (- (.capacity (.document in)) (.node-count (.document in))) spare)
    (fit in)))

(defn- span
  "A cut of the text, in the document's addresses."
  [in start end]
  [(+ (.base in) start) (+ (.base in) end)])

(defn- push
  [in kept [start end]]
  (.push (.document in) (.parent in) kept start end))

(defn- flush-text
  "The text read so far and not yet a node, up to `end`, as a text node."
  [in end]
  (when (> end (.from in))
    (push in (tree/kind :text 0) (span in (.from in) end))))

(defn- moved
  "What comes next starts at `to`."
  [in to]
  (set! (.pos in) to)
  (set! (.from in) to))

(defn- written
  "Text this pass writes itself: where it is among the document's addresses."
  [in write]
  (let [doc (.document in)
        start (.own-length doc)]
    (.room doc)
    (write (.own-buffer doc))
    [(+ (.edge in) start) (+ (.edge in) (.own-length doc))]))

(defn- decoded
  "A cut of the text with its escapes and references decoded: the source's own
  place when it has none."
  [in start end]
  (if (entity/escaped (.source in) start end)
    (written in (fn [out] (entity/unescape (.source in) start end out)))
    (span in start end)))

(defn- skip-spaces
  [in at]
  (let [^bytes text (.source in)
        n (alength text)]
    (loop [at at]
      (if (and (< at n) (scan/is-space (aget text at)))
        (recur (inc at))
        at))))

(defn- skip-blanks
  [^bytes text from to]
  (loop [i from]
    (if (and (< i to) (or (== 32 (aget text i)) (== 9 (aget text i))))
      (recur (inc i))
      i)))

(defn- line-break
  [in]
  (let [^bytes text (.source in)
        end (loop [end (.pos in)]
              (if (and (> end (.from in)) (== 32 (aget text (dec end))))
                (recur (dec end))
                end))
        hard (>= (- (.pos in) end) 2)]
    (flush-text in end)
    (push in (tree/kind (if hard :hard-break :soft-break) 0) [0 0])
    (moved in (skip-spaces in (inc (.pos in))))))

(defn- backslash
  [in]
  (let [^bytes text (.source in)
        next (if (< (inc (.pos in)) (alength text)) (aget text (inc (.pos in))) 0)]
    (cond
      (= next 0) (set! (.pos in) (inc (.pos in)))
      (== next 10)
      (do (flush-text in (.pos in))
          (push in (tree/kind :hard-break 0) [0 0])
          (moved in (skip-spaces in (+ (.pos in) 2))))
      ;; The escaped character starts the next run of text, as itself.
      (scan/is-ascii-punct next)
      (do (flush-text in (.pos in))
          (set! (.from in) (inc (.pos in)))
          (set! (.pos in) (+ (.pos in) 2)))
      :else (set! (.pos in) (inc (.pos in))))))

(defn- reference
  "A character reference, decoded where this pass writes: nothing is written
  when it is not one."
  [in]
  (let [doc (.document in)
        ^bytes text (.source in)
        start (.own-length doc)]
    (.room doc)
    (if-let [end (entity/entity text (.pos in) (.own-buffer doc))]
      (do (flush-text in (.pos in))
          (push in (tree/kind :text 0) [(+ (.edge in) start) (+ (.edge in) (.own-length doc))])
          (moved in end))
      (set! (.pos in) (inc (.pos in))))))

(defn- lines-joined
  "`text` from `start` to `end` with each line ending a space and the next
  line's indent the block's, not the code's, onto `out`."
  [^bytes text out start end]
  (let [first-end (scan/find-until text start end 10)]
    (.append-bytes out text start (if (< first-end 0) end first-end))
    (loop [from (if (< first-end 0) end (inc first-end))]
      (when (<= from end)
        (let [to (scan/find-until text from end 10)
              to (if (< to 0) end to)]
          (.append-char out 32)
          (.append-bytes out text (skip-blanks text from to) to)
          (recur (inc to)))))))

(defn- closer
  "Where the next run of exactly `run` marks is, from `start`, or -1: `last` is
  where the last run of each length was seen, and `state` how far the text is
  known. `[found state]`."
  [^bytes text mark run start last state]
  (if (>= run runs-max)
    [-1 state]
    (let [[from state]
          (cond
            (= state runs-unread) (do (Arrays/fill last 0)
                                      [start runs-some])
            ;; Known to the end, and the last run of this length was before `start`.
            (and (= state runs-all) (< (aget last run) start)) [nil state]
            :else [start state])]
      (if (nil? from)
        [-1 state]
        (loop [from from]
          (let [found (scan/find text from mark)]
            (if (< found 0)
              [-1 runs-all]
              (let [len (scan/run-at text found mark)]
                (if (== len run)
                  [found state]
                  (do (when (< len runs-max)
                        (aset last len found))
                      (recur (+ found len))))))))))))


(defn- code
  "A code span: a run of backticks up to the next run of the same length."
  [in]
  (let [^bytes text (.source in)
        run (scan/run-at text (.pos in) 96)
        start (+ (.pos in) run)
        [end state] (closer text 96 run start (.ticks-array (.stack in)) (.runs in))
        after (+ end run)
        ;; One space of padding at each end is left out when something else is between.
        strip (and (>= end 0)
                   (or (== 32 (aget text start)) (== 10 (aget text start)))
                   (or (== 32 (aget text (dec end))) (== 10 (aget text (dec end))))
                   (some #(not (or (== 32 (aget text %)) (== 10 (aget text %)))) (range start end)))
        [start end] (if strip [(inc start) (dec end)] [start end])]
    (set! (.runs in) state)
    (if (< end 0)
      (set! (.pos in) start)
      (do (flush-text in (.pos in))
          (let [sp (if (>= (scan/find-until text start end 10) 0)
                     (written in (fn [out] (lines-joined text out start end)))
                     (span in start end))]
            (push in (tree/kind :code 0) sp))
          (moved in after)))))


(defn- merge-texts
  "Text nodes that follow each other in the tree and in the text, made one."
  [in]
  (let [doc (.document in)
        parent (.parent in)]
    (loop [above parent
           node (.first doc parent)]
      (if (= node tree/none)
        (when (not= above parent)
          (recur (.parent doc above) (.next doc above)))
        (let [next (.next doc node)]
          (if (and (= t-text (.tag doc node))
                   (not= next tree/none)
                   (= t-text (.tag doc next))
                   (= (.span-start doc next) (.span-end doc node)))
            ;; Two texts that touch in the text: made one.
            (do (.set-span-end doc node (.span-end doc next))
                (.unlink doc next)
                (recur above (.next doc node)))
            (if (= tree/none (.first doc node))
              (recur above next)
              (recur node (.first doc node)))))))))

(defn- run
  [in]
  (room in)
  (let [^bytes text (.source in)
        ^longs table (.stops in)]
    (loop []
      (let [at (scan/stop text (.pos in) table)]
        (when (>= at 0)
          (set! (.pos in) at)
          (room in)
          (let [c (aget text at)
                next (if (< (inc at) (alength text)) (aget text (inc at)) 0)]
            (cond
              (== c 10) (line-break in)
              (== c 92) (when-not (and (== next 40) (bracketed in))
                          (backslash in))
              (== c 96) (code in)
              (== c 36) (math in)
              (or (== c 42) (== c 95) (== c 126)) (delims in c)
              (and (== c 91) (== next 94)) (note in)
              (== c 91) (when-not (color in)
                          (open in 1))
              (== c 123) (value in)
              ;; `![^1]` is an exclamation mark and a footnote, not an image: it is text.
              (and (== c 33) (== next 91) (not (noted in (+ at 2)))) (open in 2)
              (== c 93) (close in)
              (== c 60) (angle in)
              ;; A reference starts with a letter, a digit or a `#`: any other `&` is itself.
              (and (== c 38) (or (scan/is-ascii-alphanumeric next) (== next 35))) (reference in)
              (or (== c 58) (== c 119)) (bare in)
              :else (set! (.pos in) (inc (.pos in)))))
          (recur)))))
  (flush-text in (alength (.source in)))
  (process in no)
  (when (= 1 (.apart in))
    (merge-texts in)))

;; ---- Emphasis ----------------------------------------------------------------

(defn- push-delim!
  [^Stacks s node mark count opens closes]
  (let [^longs delims (.delims-array s)
        at (.delim-count s)]
    (when (>= (inc at) (quot (alength delims) d-size))
      (set! (.delims s) (Arrays/copyOf delims (* d-size (max stack-room (* 2 (inc at))))))
      (push-delim! s node mark count opens closes))
    (let [^longs delims (.delims-array s)
          prev (if (zero? at) no (dec at))]
      (when (pos? at)
        (d! delims prev d-next at))
      (d! delims at d-node node)
      (d! delims at d-mark mark)
      (d! delims at d-count count)
      (d! delims at d-first count)
      (d! delims at d-opens (if opens 1 0))
      (d! delims at d-closes (if closes 1 0))
      (d! delims at d-prev prev)
      (d! delims at d-next no)
      (set! (.delim-count s) (inc at)))))

(defn- delims
  [in mark]
  (let [^bytes text (.source in)
        start (.pos in)
        count (scan/run-at text start mark)
        end (+ start count)]
    ;; A longer run of tildes is text; GitHub strikes with one or two.
    (if (and (== mark 126) (> count 2))
      (set! (.pos in) end)
      (let [before (or (scan/char-before text start) \newline)
            after (or (scan/char-at text end) \newline)
            space-before (scan/is-whitespace before)
            space-after (scan/is-whitespace after)
            punct-before (scan/is-punct before)
            punct-after (scan/is-punct after)
            ;; `_` inside a word is a character of the word, and one `~` the sign of
            ;; a range (`10~20`).
            word (or (== mark 95) (and (== mark 126) (== count 1)))
            parted-before (or punct-before
                               (and (not word) (scan/is-unspaced before after scan/closing-set)))
            parted-after (or punct-after
                             (and (not word) (scan/is-unspaced after before scan/opening-set)))
            left (and (not space-after) (or (not punct-after) space-before parted-before))
            right (and (not space-before) (or (not punct-before) space-after parted-after))
            [opens closes] (if word
                             [(and left (or (not right) punct-before))
                              (and right (or (not left) punct-after))]
                             [left right])]
        (if (and (not opens) (not closes))
          ;; A run that marks nothing (`snake_case`) stays in the text around it.
          (set! (.pos in) end)
          (do (flush-text in start)
              (let [node (push in (tree/kind :text 0) (span in start end))]
                (set! (.apart in) 1)
                (moved in end)
                (push-delim! (.stack in) node mark count opens closes))))))))

(defn- unlist
  "The delimiter `at` taken off the stack's list."
  [^Stacks s at]
  (let [^longs delims (.delims-array s)
        prev (d delims at d-prev)
        next (d delims at d-next)]
    (when (not= prev no)
      (d! delims prev d-next next))
    (when (not= next no)
      (d! delims next d-prev prev))))

(defn- slot
  "Where the lowest opener a closer of this kind may still match is kept: a slot
  for each mark, whether the closer can also open, and its length modulo 3; for
  a tilde, its length."
  [^longs delims at]
  (if (= 126 (d delims at d-mark))
    (+ 11 (d delims at d-first))
    (+ (if (= 95 (d delims at d-mark)) 0 6)
       (* (d delims at d-opens) 3)
       (rem (d delims at d-first) 3))))

(defn- opener
  "The opener `closer` matches: the nearest one below it, above `bottom` and above
  the lowest one a closer of its kind was already found not to match."
  [^Stacks s closer bottom lowest]
  (let [^longs delims (.delims-array s)
        close-opens (d delims closer d-opens)
        close-first (d delims closer d-first)
        close-mark (d delims closer d-mark)
        close-count (d delims closer d-count)]
    (loop [at (d delims closer d-prev)]
      (if (or (= at no) (= at bottom) (= at lowest))
        nil
        (let [open-mark (d delims at d-mark)
              ;; A run that can both open and close matches only when the two lengths
              ;; do not add up to a multiple of 3, unless both are one.
              odd (and (or (= 1 close-opens) (= 1 (d delims at d-closes)))
                       (not= 0 (rem close-first 3))
                       (= 0 (rem (+ (d delims at d-first) close-first) 3)))
              ;; One tilde closes one, and two close two.
              strike (or (not= open-mark 126) (= (d delims at d-count) close-count))]
          (if (and (= open-mark close-mark) (= 1 (d delims at d-opens)) (not odd) strike)
            at
            (recur (d delims at d-prev))))))))

(defn- wrap
  "What lies between `opener` and `closer` made emphasis: the closer to go on
  from."
  [in opener-at closer]
  (let [doc (.document in)
        ^Stacks s (.stack in)
        ^longs delims (.delims-array s)
        mark (d delims closer d-mark)
        used (if (= mark 126)
               (d delims closer d-count)
               (if (and (>= (d delims opener-at d-count) 2) (>= (d delims closer d-count) 2))
                 2
                 1))]
    (d! delims opener-at d-count (- (d delims opener-at d-count) used))
    (d! delims closer d-count (- (d delims closer d-count) used))
    (d! delims opener-at d-next closer)
    (d! delims closer d-prev opener-at)
    (let [open (d delims opener-at d-node)
          close (d delims closer d-node)
          open-left (d delims opener-at d-count)
          close-left (d delims closer d-count)
          after (d delims closer d-next)]
      (.set-span-end doc open (- (.span-end doc open) used))
      (.set-span-start doc close (+ (.span-start doc close) used))
      (let [node (.make doc (tree/kind (cond (= mark 126) :strike
                                             (= used 2) :strong
                                             :else :emphasis)
                                        0)
                        0 0)]
        (.adopt doc node open close)
        (.insert-after doc open node))
      (when (zero? open-left)
        (.unlink doc open)
        (unlist s opener-at))
      (if (zero? close-left)
        (do (.unlink doc close)
            (unlist s closer)
            after)
        closer))))

(defn- process
  "The delimiters above `bottom` matched into emphasis, and taken off the stack."
  [in bottom]
  (let [^Stacks s (.stack in)
        lowest (long-array 14)]
    (Arrays/fill lowest bottom)
    (loop [closer (if (= bottom no) 0 (inc bottom))]
      (when (and (< closer (.delim-count s)) (not= closer no))
        (let [^longs delims (.delims-array s)
              closes (d delims closer d-closes)
              opens (d delims closer d-opens)
              next (d delims closer d-next)
              prev (d delims closer d-prev)]
          (if (zero? closes)
            (recur next)
            (let [key (slot delims closer)]
              (if-let [opener-at (opener s closer bottom (aget lowest key))]
                (recur (wrap in opener-at closer))
                (do (aset lowest key prev)
                    (when (zero? opens)
                      (unlist s closer))
                    (recur next))))))))
    (let [keep (if (= bottom no) 0 (inc bottom))]
      (when (> (.delim-count s) keep)
        (set! (.delim-count s) keep)
        (when (pos? keep)
          (d! (.delims-array s) (dec keep) d-next no))))))

;; ---- Links and images ---------------------------------------------------------

(defn- links-open?
  "Whether the text being read is inside a `[` that may still open a link."
  [^Stacks s]
  (pos? (.live s)))

(defn- open
  "A `[`, or the `![` of an image: `len` bytes."
  [in len]
  (flush-text in (.pos in))
  (let [node (push in (tree/kind :text 0) (span in (.pos in) (+ (.pos in) len)))
        ^Stacks s (.stack in)]
    (set! (.apart in) 1)
    (moved in (+ (.pos in) len))
    (let [at (.bracket-count s)
          image (if (= len 2) 1 0)]
      (when (>= (inc at) (quot (alength (.brackets-array s)) b-size))
        (set! (.brackets s) (Arrays/copyOf (.brackets-array s)
                                           (* b-size (max stack-room (* 2 (inc at)))))))
      (let [^longs brackets (.brackets-array s)]
        (when (pos? at)
          (br! brackets (dec at) b-followed 1))
        (br! brackets at b-node node)
        (br! brackets at b-image image)
        (br! brackets at b-delim (if (zero? (.delim-count s)) no (dec (.delim-count s))))
        (br! brackets at b-at (.pos in))
        (br! brackets at b-followed 0)
        (set! (.bracket-count s) (inc at))
        (set! (.live s) (+ (.live s) (if (zero? image) 1 0)))))))

(defn- pop-bracket
  "The last bracket opened, and whether it may open a link or an image."
  [^Stacks s]
  (let [at (dec (.bracket-count s))
        ^longs brackets (.brackets-array s)
        image (br brackets at b-image)
        active (or (= 1 image) (>= at (.spent s)))]
    (set! (.bracket-count s) at)
    (set! (.live s) (- (.live s) (if (and active (zero? image)) 1 0)))
    (set! (.spent s) (min (.spent s) at))
    [at active]))

(defn- spend
  "Every `[` on the stack is spent: a link's text holds no other link."
  [^Stacks s]
  (set! (.spent s) (.bracket-count s))
  (set! (.live s) 0))

(defn- inline-link
  "`(destination \"title\")` from `at`, its `(`: the two, and where it ends."
  [in at]
  (let [^bytes text (.source in)]
    (when-let [[dest-start dest-end dest-after] (link/destination text (link/spnl text (inc at)))]
      (let [spaced (link/spnl text dest-after)
            title (when (> spaced dest-after) (link/title text spaced))
            end (link/spnl text (if title (nth title 2) spaced))]
        (when (== 41 (scan/byte-of text end))
          [(decoded in dest-start dest-end)
           (when title (decoded in (nth title 0) (nth title 1)))
           (inc end)])))))

(defn- named
  "The definition a `]` at `start` names: by the label after it, else by the
  bracket's text."
  [in opener start]
  (when-not (refs/none? (.definitions in))
    (let [^bytes text (.source in)
          ^longs brackets (.brackets-array (.stack in))
          label (link/label-end text (inc start))
          key (cond
                (and label (> (- label start) 3))
                (String. ^bytes (Arrays/copyOfRange text (+ start 2) (dec label)))

                (or (nil? label) (<= (- label start) 3))
                (when (zero? (br brackets opener b-followed))
                  (String. ^bytes (Arrays/copyOfRange text (br brackets opener b-at) start)))
                :else nil)
          definition (when key (refs/get-def (.definitions in) key))]
      (when definition
        [(:dest definition) (:title definition) (or label (inc start))]))))

(defn- close
  [in]
  (let [start (.pos in)
        ^Stacks s (.stack in)]
    (if (zero? (.bracket-count s))
      (set! (.pos in) (inc (.pos in)))
      (let [[opener active] (pop-bracket s)
            found (when active
                    (or (when (== 40 (scan/byte-of (.source in) (inc start)))
                          (inline-link in (inc start)))
                        (named in opener start)))]
        (if (nil? found)
          (set! (.pos in) (inc (.pos in)))
          (let [[dest title end] found
                doc (.document in)
                ^longs brackets (.brackets-array s)
                image? (= 1 (br brackets opener b-image))
                node (.make doc (tree/kind (if image? :image :link) 0) 0 0)
                opener-node (br brackets opener b-node)
                opener-delim (br brackets opener b-delim)]
            (.set-extra doc node (first dest) (second dest))
            (when title
              (.set-num doc node (.push-title doc (first title) (second title))))
            (flush-text in start)
            (.adopt doc node opener-node tree/none)
            (.insert-after doc opener-node node)
            (.unlink doc opener-node)
            (process in opener-delim)
            (when-not image?
              (spend s))
            (moved in end)))))))

;; ---- What reads as a link with no brackets -------------------------------------

(defn- link-node
  "A link whose text is its address: `text-span` is shown, `dest` where it
  leads."
  [in dest text-span end]
  (flush-text in (.pos in))
  (let [node (push in (tree/kind :link 0) [0 0])]
    (.set-extra (.document in) node (first dest) (second dest))
    (.push (.document in) node (tree/kind :text 0) (first text-span) (second text-span))
    (moved in end)))

(defn- address-end
  "Where the address that starts at `at` ends: at a blank or a `<`, or at a wide
  mark when it is ASCII so far, its trailing punctuation left out. A `)` is left
  out while the address closes more brackets than it opens. The brackets are
  counted once, when a `)` first ends it, and the count kept as the end moves
  back: a long run of them stays linear, and an address with none is never
  counted."
  [in at prefix]
  (let [^bytes text (.source in)
        n (alength text)
        run (fn [from ascii?]
              (loop [i from]
                (if (and (< i n)
                         (not (scan/is-blank (aget text i)))
                         (not= 60 (aget text i))
                         (or (not ascii?) (>= (aget text i) 0)))
                  (recur (inc i))
                  i)))
        end (let [end (run (+ at prefix) true)]
              (if (scan/is-wide-mark (or (scan/char-at text end) \space))
                end
                (run end false)))
        trailing (set #{63 33 46 44 58 42 95 126 39 34 59})
        ;; What reads as a character reference at the end (`&hl;`) is not the address's.
        reference? (fn [end]
                     (and (== 59 (aget text (dec end)))
                          (let [amp (loop [i (dec end)]
                                      (cond
                                        (< i at) nil
                                        ;; The last byte that is neither alphanumeric nor a `;`.
                                        (let [c (aget text i)]
                                          (and (not (scan/is-ascii-alphanumeric c)) (not= c 59))) i
                                        :else (recur (dec i))))]
                            (and amp (== 38 (aget text amp))
                                 (< (+ (- amp at) 2) (- end at))))))]
    (loop [end end unopened nil]
      (let [last (aget text (dec end))
            ;; How many more `)` than `(` the address holds, once a `)` asks.
            unopened (if (== last 41)
                       (or unopened (auto/more-closing text at end))
                       unopened)
            trails (cond
                     (contains? trailing last) true
                     (== last 41) (pos? unopened)
                     :else false)]
        (if (reference? end)
          (let [cut (loop [i (dec end)]
                      (if (and (> i at) (not= 38 (aget text i)))
                        (recur (dec i))
                        i))]
            (recur cut (when unopened (- unopened (auto/more-closing text cut end)))))
          (if (or (not trails) (<= end (+ at prefix)))
            end
            (recur (dec end) (if (== last 41) (dec unopened) unopened))))))))

(defn- bare
  "A bare address, as GitHub links one, outside any link's own text: `http://`,
  `https://` or `ftp://` after anything but a letter or a `<`, or `www.` after a
  break in the text."
  [in]
  (let [here (.pos in)
        ^bytes text (.source in)
        before-ok (fn [^String scheme]
                    (let [len (.length scheme)]
                      (and (>= here len)
                           (scan/starts-with? text here (.getBytes "://"))
                           (scan/starts-with? text (- here len) (.getBytes scheme)))))
        scheme (cond
                 (before-ok "https") 5
                 (before-ok "http") 4
                 (before-ok "ftp") 3
                 :else 0)
        at (- here scheme)
        last (if (pos? at) (aget text (dec at)) 32)
        [prefix starts] (if (pos? scheme)
                          (let [angle (or (== last 60)
                                          (and (>= at 4) (scan/starts-with? text (- at 4) (.getBytes "&lt;"))))]
                            [(+ scheme 3) (and (not (scan/is-ascii-letter last)) (not angle))])
                          (let [starts (or (scan/is-blank last) (contains? #{42 95 126 40} last))]
                            [4 (and starts (scan/starts-with? text here (.getBytes "www.")))]))
        end (if (and starts (not (links-open? (.stack in))))
              (address-end in at prefix)
              at)]
    (if (<= end (+ at prefix))
      (set! (.pos in) (inc (.pos in)))
      (do (flush-text in at)
          (moved in at)
          (let [text-span (span in at end)
                dest (if (zero? scheme)
                       (let [address (String. ^bytes (Arrays/copyOfRange text at end))]
                         (written in (fn [out] (.append-string out "http://") (.append-string out address))))
                       text-span)]
            (link-node in dest text-span end))))))

(defn- angle
  [in]
  (let [at (.pos in)
        ^bytes text (.source in)
        n (alength text)]
    (when-not (component in)
      (if-let [end (auto/uri-end text at n)]
        (let [sp (span in (inc at) (dec end))]
          (link-node in sp sp end))
        (if-let [end (auto/email-end text at n)]
          (let [address (String. ^bytes (Arrays/copyOfRange text (inc at) (dec end)))
                dest (written in (fn [out] (.append-string out "mailto:") (.append-string out address)))]
            (link-node in dest (span in (inc at) (dec end)) end))
          (if-let [end (tag/html text at n)]
            (do (flush-text in at)
                (push in (tree/kind :html 0) (span in at end))
                (moved in end))
            (set! (.pos in) (inc (.pos in)))))))))

;; ---- Formulas -------------------------------------------------------------------

(defn- is-padded
  "Whether a formula has a space at each end and something else between."
  [^bytes latex from to]
  (and (> (- to from) 2)
       (== 32 (aget latex from))
       (== 32 (aget latex (dec to)))
       (some #(not (or (== 32 (aget latex %)) (== 9 (aget latex %)))) (range from to))))

(defn- formula-span
  "The formula's LaTeX: a line ending a space, the next line's indent the block's,
  and one space of padding at each end left out."
  [in start end]
  (let [^bytes text (.source in)
        sp (if (>= (scan/find-until text start end 10) 0)
             (written in (fn [out] (lines-joined text out start end)))
             (span in start end))
        padded (if (= (+ (.base in) start) (first sp))
                 (is-padded text start end)
                 (let [^bytes own (.slice (.own-buffer (.document in))
                                          (- (first sp) (.edge in)) (- (second sp) (.edge in)))]
                   (is-padded own 0 (alength own))))]
    (if padded
      [(inc (first sp)) (dec (second sp))]
      sp)))

(defn- math
  [in]
  (let [^bytes text (.source in)
        run (scan/run-at text (.pos in) 36)
        start (+ (.pos in) run)
        [end state]
        (if (> run 1)
          (closer text 36 run start (.dollars-array (.stack in)) (.dollar-runs in))
          (let [end (cond
                      (dollars/opens? text (.pos in)) (single in start)
                      (dollars/opens-priced? text (.pos in)) (let [end (single in start)]
                                                               (if (and (>= end 0) (dollars/math-sign? text start end))
                                                                 end -1))
                      :else -1)]
            [end runs-unread]))]
    (when (> run 1)
      (set! (.dollar-runs in) state))
    (if (< end 0)
      (set! (.pos in) start)
      (do (flush-text in (.pos in))
          (push in (tree/kind :math 0) (formula-span in start end))
          (moved in (+ end run))))))

(defn- bracketed
  "`\\(…\\)`, where formulas are read and it looks like one: whether it was taken."
  [in]
  (let [^bytes text (.source in)
        start (+ (.pos in) 2)
        end (when (or (= marks-math (.marks in)) (= marks-widgets (.marks in)))
              (formula/bracket-end text start 41))
        looks (when end
                (formula/looks (String. ^bytes (Arrays/copyOfRange text start end)) false false))]
    (if-not looks
      false
      (let [[start stop] (scan/unpack (scan/trimmed text start end))]
        (flush-text in (.pos in))
        (push in (tree/kind :math 0) (formula-span in start stop))
        (moved in (+ end 2))
        true))))

(defn- single
  "The single `$` that closes a formula opened before `start`, or -1. The text is
  read to its end for one at most once: a closer found is taken, and none found
  holds for every `$` after."
  [in start]
  (if (>= start (.no-single in))
    -1
    (let [^bytes text (.source in)
          found (loop [from start]
                  (let [found (scan/find text from 36)]
                    (if (< found 0)
                      :none
                      (let [len (scan/run-at text found 36)]
                        (if (and (== len 1) (dollars/closes? text found))
                          found
                          (recur (+ found len)))))))]
      (if (= found :none)
        (do (set! (.no-single in) start) -1)
        found))))

;; ---- Footnotes -----------------------------------------------------------------

(defn- noted
  "Whether a `^` is at `at` where the document defines footnotes: a `!` before
  its `[` is no image's."
  [in at]
  (and (not (notes/none? (.footnotes in)))
       (== 94 (scan/byte-of (.source in) at))))

(defn- footnote-ref
  "The reference at the `[`: where its `]` is, and the footnote's number."
  [in]
  (when-not (notes/none? (.footnotes in))
    (let [^bytes text (.source in)
          start (+ (.pos in) 2)
          ;; Where the last label looked for stopped holds for every one that starts
          ;; before it: a text of `[^` alone is read once.
          stop (if (< (.note-stop in) start)
                 (let [stop (notes/stop text start (alength text))]
                   (set! (.note-stop in) stop)
                   stop)
                 (.note-stop in))
          label (notes/label text start stop)]
      (when-let [number (and label (notes/refer! (.footnotes in) label))]
        [stop number]))))

(defn- note
  "At a `[` before a `^`: a reference, or a bracket."
  [in]
  (if-let [[end number] (footnote-ref in)]
    (do (flush-text in (.pos in))
        (let [node (push in (tree/kind :footnote-ref 0) (span in (+ (.pos in) 2) end))]
          (.set-num (.document in) node number))
        (moved in (inc end)))
    (open in 1)))

;; ---- Generative Markdown in a line ---------------------------------------------

(def ^:private span-words
  "The longest a span's words are: a few words, not a paragraph."
  300)

(def ^:private span-list
  "The longest a span's list of attributes is."
  256)

(def ^:private reach
  "The longest a value's expression or a component's tag in a line is: a `{` or a
  `<` with no close near it is text, and the text is not searched to its end at
  each one."
  4096)

(def ^:private deepest
  "The deepest spans and components in a line stand in one another; deeper,
  Markdown reads them."
  16)

(def ^:private palette (vec tree/palette))

(defn- bracket-close
  "Where the `[` at `open` closes within reach, brackets inside it counted,
  escapes skipped."
  [^bytes text open]
  (loop [at (inc open) depth 0]
    (if (< at (min (alength text) (+ open span-words)))
      (let [c (aget text at)]
        (cond
          (== c 92) (recur (+ at 2) depth)
          (== c 91) (recur (inc at) (inc depth))
          (and (== c 93) (zero? depth)) at
          (== c 93) (recur (inc at) (dec depth))
          :else (recur (inc at) depth)))
      nil)))

(defn- word-at
  "A name from `from`, in the span's list up to `limit`: `[start end]`, or nil."
  [^bytes text from limit first?]
  (loop [i from]
    (if (< i limit)
      (let [c (aget text i)]
        (if (scan/is-ascii-alphabetic c)
          (recur (inc i))
          (if (and (or (not first?) (pos? (- i from)))
                   (or (scan/is-ascii-digit c) (== c 95) (== c 45)))
            (recur (inc i))
            i)))
      i)))

(defn- hue-at
  "A hue's place in the palette, from 1, or nil."
  [^bytes text from to]
  (some (fn [[i hue]]
          (when (.equalsIgnoreCase (String. ^bytes (Arrays/copyOfRange text from to)) hue)
            (inc i)))
        (map-indexed vector palette)))

(defn- look
  "The span's look from its list at `at` (`{.blue .mark}`, `{blue}`,
  `{color=blue}`): its hue's place in the palette from 1 (0 for none), whether it
  is marked, and where the list ends."
  [^bytes text at]
  (let [limit (min (alength text) (+ at span-list))]
    (loop [next (inc at) class nil color nil mark false]
      (let [c (if (< next limit) (aget text next) 0)]
        (cond
          (or (== c 32) (== c 9)) (recur (inc next) class color mark)
          (== c 125) (when (or class color mark)
                       [(or color class 0) mark (inc next)])
          (or (== c 46) (== c 35) (scan/is-ascii-alphabetic c))
          (let [dotted (or (== c 46) (== c 35))
                name-start (if dotted (inc next) next)
                name-end (word-at text name-start limit true)]
            (if (nil? name-end)
              nil
              (if (or dotted (not= 61 (scan/byte-of text name-end)))
                (recur name-end
                       (or class (hue-at text name-start name-end))
                       color
                       (or mark (.equalsIgnoreCase (String. ^bytes (Arrays/copyOfRange text name-start name-end)) "mark")))
                (let [quote (let [q (scan/byte-of text (inc name-end))]
                              (when (or (== q 34) (== q 39)) q))]
                  (if quote
                    (let [close (loop [i (+ name-end 2)]
                                  (cond
                                    (>= i limit) nil
                                    (== (aget text i) quote) i
                                    :else (recur (inc i))))]
                      (when close
                        (recur (inc close) class (hue-at text (+ name-end 2) close) mark)))
                    (let [value-start (inc name-end)
                          value-end (loop [i value-start]
                                       (if (and (< i limit) (not (contains? #{32 9 10 13 34 39 123 125 61} (aget text i))))
                                         (recur (inc i))
                                         i))]
                      (when (> value-end value-start)
                        (recur value-end class (hue-at text value-start value-end) mark))))))))
          :else nil)))))

(defn- nested
  "The text from `start` to `end`, read into inlines under `parent` with stacks of
  its own."
  [in parent start end]
  (let [sub (Arrays/copyOfRange (.source in) start end)]
    (run (Inline. (.document in) (.definitions in) (.footnotes in) (stacks) sub
                  (+ (.base in) start) (.edge in) parent (.stops in) (.pace in) (.widgets in)
                  (.marks in) 0 0 runs-unread runs-unread Long/MAX_VALUE 0 0 (inc (.depth in)) -1))))

(defn- find-span-end
  "Where the next `]{` is, from `at` on, or -2 when there is none."
  [^bytes text at]
  (loop [i at]
    (let [found (scan/find-until text i (alength text) 93)]
      (if (< found 0)
        -2
        (if (and (< (inc found) (alength text)) (== 123 (aget text (inc found))))
          found
          (recur (inc found)))))))

(defn- color
  "`[words]{.blue}`: the words in a hue of the palette, `.mark` behind them.
  Whether it was one."
  [in]
  (let [at (.pos in)
        ^bytes text (.source in)]
    (if (or (nil? (.widgets in))
            (not (:colors (.widgets in)))
            (>= (.depth in) deepest)
            (== 33 (scan/byte-of text (inc at))))
      false
      (let [next (if (and (not= -1 (.spans in)) (>= (.spans in) at))
                   (.spans in)
                   (let [found (find-span-end text at)]
                     (set! (.spans in) found)
                     found))]
        (if (or (= next -2) (nil? (bracket-close text at)) (not= 123 (scan/byte-of text (inc (bracket-close text at)))))
          false
          (if-let [[hue mark end] (look text (inc close))]
            (do (flush-text in at)
                (let [node (push in (tree/kind :color (if mark 1 0)) [0 0])]
                  (.set-num (.document in) node hue)
                  (nested in node (inc at) close))
                (moved in end)
                true)
            false))))))

(defn- value
  "`{expression}` inside a component: its value. Anywhere else a `{` is a
  character."
  [in]
  (let [at (.pos in)
        ^bytes text (.source in)
        n (alength text)
        close (wtags/closing-brace text at (min n (+ at reach)))
        source (when close (String. ^bytes (Arrays/copyOfRange text (inc at) close)))
        taken (and source
                   (not (every? scan/white-space? source))
                   (not (contains? #{\# \/ \:} (first source))))]
    (if taken
      (do (flush-text in at)
          (push in (tree/kind :value 0) (span in (inc at) close))
          (moved in (inc close)))
      (set! (.pos in) (inc (.pos in))))))

(defn- component
  "`<badge color=green>A2</badge>`: a component in a line, up to its own closing
  tag. Whether it was one."
  [in]
  (let [at (.pos in)
        widgets (.widgets in)]
    (if (or (nil? widgets) (>= (.depth in) deepest))
      false
      (let [^bytes text (.source in)
            n (alength text)
            rest (Arrays/copyOfRange text at n)
            name (wtags/opener rest (:inlines widgets))]
        (if (nil? name)
          false
          (let [[tag alone] (wtags/opening-tag text at (min n (+ at reach)))
                tag (or tag -1)]
            (if (< tag 0)
              false
              (let [[inner-start inner-end end]
                    (if alone
                      [tag tag tag]
                      (let [close (wtags/line (wtags/scan-of name) text at n)
                            end (or close (- n at))
                            name-bytes (.getBytes ^String name)
                            closer (when close
                                     ;; The last `</` followed by the name, as `rmatch_indices` finds it.
                                     (loop [found (- (+ at end) 2)]
                                       (cond
                                         (< found at) nil
                                         (and (== 60 (aget text found)) (== 47 (aget text (inc found)))
                                              (scan/starts-with? text (+ found 2) name-bytes)) found
                                         :else (recur (dec found)))))]
                        [tag (max tag (or closer (+ at end))) end]))]
                (flush-text in at)
                (let [node (push in (tree/kind :component 0) (span in at (+ at tag)))]
                  (.set-extra (.document in) node
                              (+ (.base in) at 1)
                              (+ (.base in) at 1 (alength (.getBytes ^String name))))
                  (when (> inner-end inner-start)
                    (nested in node (+ at inner-start) inner-end)))
                (moved in (+ at end))
                true))))))))

;; ---- Every block read --------------------------------------------------------

(defn- has-inlines?
  "Whether a block's text is read into inlines."
  [doc id]
  (let [tag (.tag doc id)]
    (and (not= tree/none (.parent doc id))
         (or (= tag t-paragraph) (= tag t-heading) (= tag t-row)))))

(defn- length-of
  [doc id]
  (max 0 (- (.span-end doc id) (.span-start doc id))))

(defn- end-of
  "Where the blocks of `node` end among those the block pass made: its last one,
  the last of that and so on was made last, as a block holds only what came
  while it was open."
  [doc node]
  (loop [last node]
    (let [child (.last doc last)]
      (if (= child tree/none)
        (inc last)
        (recur child)))))

(deftype Walk [doc definitions footnotes ^Stacks stacks reads-map ^bytes old ^long edge pace
               ^:unsynchronized-mutable ^long spare]
  Object
  (document [this] doc)
  (definitions [this] definitions)
  (footnotes [this] footnotes)
  (stack [this] stacks)
  (reads [this] reads-map)
  (old-buffer [this] old)
  (edge [this] edge)
  (pace [this] pace))

(defn- cut
  "The text at `start` to `end` of the document, as bytes: the source's, or the
  block pass's own."
  [walk start end]
  (let [^bytes source (.source-bytes (.document walk))
        ^bytes old (.old-buffer walk)
        edge (alength source)]
    (if (< start edge)
      (Arrays/copyOfRange source start (min end edge))
      (let [from (- start edge)
            to (max 0 (- end edge))]
        (if (<= from to)
          (.slice old from to)
          (byte-array 0))))))

(defn- text-in
  "The text `bytes`, addressed from `base`, read into inlines under `parent`."
  [walk parent ^bytes bytes base]
  (let [reads (.reads walk)
        marks (cond (:within reads) marks-widgets
                    (:math reads) marks-math
                    (:gfm reads) marks-github
                    :else marks-commonmark)
        table (scan/stop-tables (nth [:commonmark :github :math :widgets] marks))
        first (scan/stop bytes 0 table)]
    ;; Nothing in it can mean anything, as in most cells of a table: it is one text.
    (if (< first 0)
      (when (pos? (alength bytes))
        (.push (.document walk) parent (tree/kind :text 0) base (+ base (alength bytes))))
      (do (clear-brackets! (.stack walk))
          (run (Inline. (.document walk) (.definitions walk) (.footnotes walk) (.stack walk) bytes
                        base (.edge walk) parent table (.pace walk) (:widgets reads)
                        marks first 0 runs-unread runs-unread Long/MAX_VALUE 0 0 0 -1))))))

(defn- inlines
  "The text at `span`, without the blanks at its ends, read into inlines under
  `parent`."
  [walk parent start end]
  (let [^bytes text (cut walk start end)
        [from to] (scan/unpack (scan/trimmed text 0 (alength text)))]
    (text-in walk parent (Arrays/copyOfRange text from to) (+ start from))))

(defn- paragraph
  [walk node start end made]
  (let [doc (.document walk)
        parent (.parent doc node)
        above (.tag doc parent)
        reads (.reads walk)]
    (if (not= tree/none (.prev doc node))
      (inlines walk node start end)
      (if (and (:forms reads) (= above t-quote))
        (let [^bytes text (cut walk start end)
              taken (forms/marker doc parent node text start made)]
          (when (not= tree/none (.parent doc node))
            (inlines walk node (+ start taken) end)))
        (let [start (if (and (:gfm reads) (= above t-item))
                      ;; GitHub's task: `[ ]` or `[x]`, then a space, where an item's text starts.
                      (let [^bytes text (cut walk start end)]
                        (if (and (>= (alength text) 4)
                                 (== 91 (aget text 0)) (== 93 (aget text 2)) (scan/is-blank (aget text 3)))
                          (let [task (cond (== 32 (aget text 1)) 1
                                           (or (== 120 (aget text 1)) (== 88 (aget text 1))) 2
                                           :else 0)]
                            (if (pos? task)
                              (do (.set-kind doc parent (tree/kind :item task))
                                  (+ start 3))
                              start))
                          start))
                      start)]
          (inlines walk node start end))))))

(defn- escaped-pipe?
  "Whether `text` from `start` to `end` holds a backslash and a pipe."
  [^bytes text start end]
  (loop [i start]
    (if (< i end)
      (if (and (== 92 (aget text i)) (< (inc i) end) (== 124 (aget text (inc i))))
        true
        (recur (inc i)))
      false)))

(defn- row
  "A row's cells, as many as the table has columns: one short of them is filled
  with empty cells while there are any to spare, what is past them is left out."
  [walk node start end]
  (let [doc (.document walk)
        table-id (.parent doc node)
        first (.num doc table-id)
        columns (.extra-start doc table-id)
        ^bytes text (cut walk start end)
        aligns (.aligns-vector doc)
        found (volatile! 0)]
    ;; Each cell first, holding where its text is in the row's; then each one's inlines.
    (doseq [[cell-start cell-end] (table/cells text 0 (alength text))]
      (when (< @found columns)
        (.push doc node (tree/kind :cell (nth aligns (+ first @found))) cell-start cell-end)
        (vswap! found inc)))
    ;; The cells are the block pass's work, not their text's: what the inlines make
    ;; is reckoned without them, and from where each cell is in the row.
    (set! (.blocks (.pace walk)) (+ (.blocks (.pace walk)) @found))
    (let [read-at (.read (.pace walk))
          piped (>= (scan/find text 0 92) 0)]
      (loop [cell (.first doc node)]
        (when (not= cell tree/none)
          (let [cell-start (.span-start doc cell)
                cell-end (.span-end doc cell)
                _ (set! (.read (.pace walk)) (+ read-at cell-start))
                _ (.set-span doc cell 0 0)
                cell-text (Arrays/copyOfRange text cell-start cell-end)
                next-cell (.next doc cell)]
            (if (and piped (escaped-pipe? text cell-start cell-end))
              ;; A pipe written `\|` is the cell's text: read from a copy that has it so.
              (let [replaced (.getBytes (str/replace (String. ^bytes cell-text) "\\|" "|"))
                    base (+ (.edge walk) (.own-length doc))]
                (.room doc)
                (.write-bytes doc replaced 0 (alength replaced))
                (text-in walk cell replaced base))
              (text-in walk cell cell-text (+ start cell-start)))
            (recur next-cell))))
        (set! (.read (.pace walk)) read-at))
    (loop [column @found]
      (when (and (< column columns) (pos? (.spare walk)))
        (set! (.spare walk) (dec (.spare walk)))
        (set! (.blocks (.pace walk)) (inc (.blocks (.pace walk))))
        (.push doc node (tree/kind :cell (nth aligns (+ first column))) 0 0)
        (recur (inc column))))))

(defn- blocks-in
  "The blocks made from `from` up to `to`, in the order they were made, but the
  footnotes among them: those are read once the rest are."
  [walk from to made]
  (let [doc (.document walk)]
    (loop [id from]
      (when (< id to)
        (let [tag (.tag doc id)]
          (if (= tag t-footnote)
            (recur (end-of doc id))
            (do (when (has-inlines? doc id)
                  (let [start (.span-start doc id)
                        end (.span-end doc id)]
                    (cond
                      (= tag t-paragraph) (paragraph walk id start end made)
                      (= tag t-heading) (inlines walk id start end)
                      :else (row walk id start end))
                    (set! (.read (.pace walk)) (+ (.read (.pace walk)) (length-of doc id)))))
                (recur (inc id)))))))))

(defn read
  "Every block of `doc` read into its inlines, in the order the blocks were read:
  a paragraph's and a heading's text, a table row's cells. A footnote's are read
  once the rest are, in the order the footnotes are first referred to, so a
  reference inside one is numbered after the text's own."
  [doc definitions footnotes reads]
  (let [old (.own-buffer doc)
        _ (.replace-own doc (tree/buffer 0))
        blocks (.node-count doc)
        pace (Pace. blocks 0 0)
        ^bytes source (.source-bytes doc)
        walk (Walk. doc definitions footnotes (stacks) reads old
                    (+ (alength source) (.length old)) pace (alength source))
        total (volatile! 0)]
    ;; Room for the inlines: a short text's at once, a long one's for its first part;
    ;; then each time little is left, for the rest by how many the text read so far
    ;; took (`fit`).
    (dotimes [id blocks]
      (when (has-inlines? doc id)
        (vswap! total + (length-of doc id))))
    (set! (.total pace) @total)
    (.reserve doc (inc (quot (if (< @total tree/short-limit) @total (quot @total 8)) tree/inline)))
    (let [made (atom [])]
      (blocks-in walk 0 blocks made)
      ;; A footnote read may refer to more: the list is walked as it grows.
      (loop [told 0]
        (when-let [note (notes/told footnotes told)]
          (blocks-in walk (inc note) (end-of doc note) made)
          (recur (inc told))))
      ;; What the block pass wrote comes first, then what this pass wrote.
      (let [written (.own-buffer doc)]
        (if (zero? (.length written))
          (.replace-own doc old)
          (do (.room-for old (.length written))
              (.append-bytes old (.slice written 0 (.length written)) 0 (.length written))
              (.replace-own doc old))))
      (forms/labels doc made)
      (notes/gather! footnotes doc)
      doc)))
