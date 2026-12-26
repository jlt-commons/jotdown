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
            [jotdown.widgets.tags :as wtags]
            [jolt.native :refer [native]])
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

(defn- stack-push-delim
  "The delimiter at `at` of `delims`: `node`, `mark`, `cnt` marks, `flags` from
  classify-delims; the count one more."
  ^long [^longs delims ^long at ^long node ^long mark ^long cnt ^long flags]
  (native ^:hold-gc [^longs delims ^long at ^long node ^long mark ^long cnt ^long flags]
    (let [b0 (* at 8)
          prev (if (== at 0) -1 (dec at))]
      (if (> at 0) (aset delims (+ (* prev 8) 7) at) 0)
      (aset delims b0 node)
      (aset delims (+ b0 1) mark)
      (aset delims (+ b0 2) cnt)
      (aset delims (+ b0 3) cnt)
      (aset delims (+ b0 4) (if (== 0 (bit-and flags 1)) 0 1))
      (aset delims (+ b0 5) (if (== 0 (bit-and flags 2)) 0 1))
      (aset delims (+ b0 6) prev)
      (aset delims (+ b0 7) -1)
      (inc at))))

(deftype Stacks [^:unsynchronized-mutable ^longs delims ^:unsynchronized-mutable ^long delim-count
                 ^:unsynchronized-mutable ^longs brackets ^:unsynchronized-mutable ^long bracket-count
                 ^:unsynchronized-mutable ^long spent ^:unsynchronized-mutable ^long live
                 ^longs ticks ^longs dollars ^longs lowest]
  Object
  (delims-array [this] delims)
  (brackets-array [this] brackets)
  (ticks-array [this] ticks)
  (dollars-array [this] dollars)
  (lowest-array [this] lowest)
  (clear-brackets [this]
    (set! bracket-count 0)
    (set! spent 0)
    (set! live 0)
    nil)
  (spend-all [this]
    (set! spent bracket-count)
    (set! live 0)
    nil)
  (pop-bracket [this]
    (let [at (dec bracket-count)
          image (aget brackets (+ (* at b-size) b-image))
          active (or (= 1 image) (>= at spent))]
      (set! bracket-count at)
      (set! live (- live (if (and active (zero? image)) 1 0)))
      (set! spent (min spent at))
      (+ at (if active 4294967296 0)))))

(defn stacks
  "The stacks one block's inlines are read with, kept from block to block."
  []
  (Stacks. (long-array 0) 0 (long-array 0) 0 0 0 (long-array runs-max) (long-array runs-max)
           (long-array 14)))

(defn- d
  [^longs delims ^long at ^long slot]
  (aget delims (+ (* at d-size) slot)))

(defn- d!
  [^longs delims ^long at ^long slot ^long value]
  (aset delims (+ (* at d-size) slot) value))

(defn- br
  [^longs brackets ^long at ^long slot]
  (aget brackets (+ (* at b-size) slot)))

(defn- br!
  [^longs brackets ^long at ^long slot ^long value]
  (aset brackets (+ (* at b-size) slot) value))

(defn- clear-brackets!
  [^Stacks s]
  (.clear-brackets s))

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

(def ^:private k-text (tree/kind :text 0))
(def ^:private k-soft-break (tree/kind :soft-break 0))
(def ^:private k-hard-break (tree/kind :hard-break 0))
(def ^:private k-code (tree/kind :code 0))
(def ^:private k-link (tree/kind :link 0))
(def ^:private k-image (tree/kind :image 0))
(def ^:private k-html (tree/kind :html 0))
(def ^:private k-math (tree/kind :math 0))
(def ^:private k-footnote-ref (tree/kind :footnote-ref 0))
(def ^:private k-component (tree/kind :component 0))
(def ^:private k-value (tree/kind :value 0))
(def ^:private k-color (tree/kind :color 0))
(def ^:private k-color-mark (tree/kind :color 1))
(def ^:private k-emphasis (tree/kind :emphasis 0))
(def ^:private k-strong (tree/kind :strong 0))
(def ^:private k-strike (tree/kind :strike 0))

(def ^:private t-text (tree/kind-tags :text))
(def ^:private t-paragraph (tree/kind-tags :paragraph))
(def ^:private t-heading (tree/kind-tags :heading))
(def ^:private t-item (tree/kind-tags :item))
(def ^:private t-quote (tree/kind-tags :quote))
(def ^:private t-row (tree/kind-tags :row))
(def ^:private t-footnote (tree/kind-tags :footnote))
(def ^:private t-cell (tree/kind-tags :cell))

(def ^:private b-http-prefix (.getBytes "http://"))
(def ^:private no-single-none 1125899906842624)

(declare process run paragraph row blocks-in text-in inline-link named
         bracketed math delims code note color open value close angle bare
         reference line-break backslash noted single component nested look closer written lines-joined)

(deftype Inline [^jotdown.tree.Document doc refs notes ^Stacks stacks ^bytes text ^long base ^long edge ^long parent
                 ^longs table widgets
                 ^:unsynchronized-mutable ^long marks
                 ^:unsynchronized-mutable ^long pos
                 ^:unsynchronized-mutable ^long from
                 ^:unsynchronized-mutable ^long runs
                 ^:unsynchronized-mutable ^long dollar-runs
                 ^:unsynchronized-mutable ^long no-single
                 ^:unsynchronized-mutable ^long note-stop
                 ^:unsynchronized-mutable ^long apart
                 ^:unsynchronized-mutable ^long depth
                 ^:unsynchronized-mutable ^long spans
                 ^:unsynchronized-mutable ^long link-ds
                 ^:unsynchronized-mutable ^long link-de
                 ^:unsynchronized-mutable ^long link-ts
                 ^:unsynchronized-mutable ^long link-te
                 ^:unsynchronized-mutable ^longs delims
                 ^:unsynchronized-mutable ^long delim-count
                 ^:unsynchronized-mutable ^longs brackets
                 ^:unsynchronized-mutable ^long bracket-count
                 ^:unsynchronized-mutable ^long spent
                 ^:unsynchronized-mutable ^long live
                 ^long has-defs]
  Object
  (document [this] doc)
  (definitions [this] refs)
  (footnotes [this] notes)
  (stack [this] stacks)
  (source [this] text)
  (widgets [this] widgets)
  (stops [this] table)
  (has-defs [this] has-defs)
  (push-node [this kept ^long start ^long end]
    (let [^long s (+ (long base) start)
          ^long e (+ (long base) end)]
      (.push doc parent kept (+ s (* e 4294967296)))))
  (push-abs-node [this kept ^long start ^long end]
    (.push doc parent kept (+ start (* end 4294967296))))
  (move-to [this ^long to]
    (set! pos to)
    (set! from to)
    nil)
  (flush-text-to [this ^long end]
    (let [^long f from]
      (when (> end f)
        (let [^long b base
              ^long s (+ b f)
              ^long e (+ b end)]
          (.push doc parent k-text (+ s (* e 4294967296))))
        nil)))
  (line-break [this]
    (let [^bytes bs text
          ^long p pos
          ^long f from
          ^long end (loop [^long end p]
                      (if (and (> end f) (== 32 (aget bs (dec end))))
                        (recur (dec end))
                        end))
          hard? (>= (- p end) 2)
          ^jotdown.tree.Document d doc
          ^long b base
          ^long par parent
          ^long n (alength bs)]
      (when (> end f)
        (.push d par k-text (+ (+ b f) (* (+ b end) 4294967296))))
      (.push d par (if hard? k-hard-break k-soft-break)
             (+ (+ b p) (* (+ b p) 4294967296)))
      (let [^long to (loop [^long i (inc p)]
                       (if (< i n)
                         (let [c (aget bs i)]
                           (if (or (== c 32) (== c 9))
                             (recur (inc i))
                             i))
                         i))]
        (set! pos to)
        (set! from to)))
    nil)
  (process [this ^long bottom]
    (let [^long dc delim-count
          ^long keep (if (= bottom no) 0 (inc bottom))]
      (when (> dc keep)
        (let [^longs ds delims
              ^long marks (loop [^long i keep ^long total 0]
                            (if (< i dc)
                              (recur (inc i) (+ total (aget ds (+ (* i d-size) d-count))))
                              total))
              ^jotdown.tree.Document d doc
              ^longs lowest (.lowest-array stacks)]
          (.reserve d (quot marks 2))
          (let [^longs nodes (.nodes-array d)
                ^long r (tree/process-emphasis! nodes (.node-count d) ds
                                                dc bottom lowest
                                                k-strike k-strong k-emphasis)]
            (.set-count d (rem r 4294967296))
            (set! delim-count (quot r 4294967296))))))
    nil)
  (delims [this ^long mark]
    (let [^bytes bs text
          ^long start pos
          ^long r (scan/classify-delims bs start mark)
          ^long cnt (bit-and r 0xffffff)
          ^long flags (quot r 16777216)
          ^long end (+ start cnt)]
      (if (zero? (bit-and flags 4))
        (set! pos end)
        (let [^jotdown.tree.Document d doc
              ^long b base
              ^long par parent
              ^long fr from]
          (when (> start fr)
            (let [^long s (+ b fr)
                  ^long e (+ b start)]
              (.push d par k-text (+ s (* e 4294967296)))))
          (let [^long node (.push d par k-text (+ (+ b start) (* (+ b end) 4294967296)))
                ^longs delims0 delims
                ^long at delim-count
                ^longs ds (if (>= (* (inc at) d-size) (alength delims0))
                            (let [^longs grown (Arrays/copyOf delims0 (* d-size (max stack-room (* 2 (inc at)))))]
                              (set! delims grown)
                              (set! (.delims stacks) grown)
                              grown)
                            delims0)]
            (set! delim-count (stack-push-delim ds at node mark cnt flags)))
          (set! apart 1)
          (set! pos end)
          (set! from end)))
      nil))
  (run [this]
    (let [^bytes bs text
          ^long n (alength bs)
          ^longs tbl table]
      (loop []
        (let [^long at (scan/stop bs (long pos) tbl)]
          (when (>= at 0)
            (set! pos at)
            (let [^long c (aget bs at)
                  ^long next (if (< (inc at) n) (aget bs (inc at)) 0)]
              (case (long c)
                (42 95 126) (.delims this c)
                93 (.close this)
                10 (.line-break this)
                91 (if (== next 94)
                     (note this)
                     (if (and widgets (color this))
                       nil
                       (.open this 1)))
                58 (if (and (== next 47) (< (+ at 2) n) (== 47 (aget bs (+ at 2))))
                     (.bare this)
                     (set! pos (inc at)))
                96 (.code this)
                38 (if (or (scan/is-ascii-alphanumeric next) (== next 35))
                     (.reference this)
                     (set! pos (inc at)))
                60 (angle this)
                92 (when-not (and (== next 40) (bracketed this))
                     (backslash this))
                36 (math this)
                123 (value this)
                33 (if (and (== next 91) (not (noted this (+ at 2))))
                     (.open this 2)
                     (set! pos (inc at)))
                119 (if (and (== next 119)
                             (< (+ at 3) n)
                             (== 119 (aget bs (+ at 2)))
                             (== 46 (aget bs (+ at 3))))
                      (.bare this)
                      (set! pos (inc at)))
                (set! pos (inc at))))
            (recur))))
      (.flush-text-to this n)
      (.process this no)
      (when (== 1 (long apart))
        (tree/merge-texts! doc parent t-text))
      nil))
  (reference [this]
    (let [^bytes bs text
          ^long p pos
          ^long n (alength bs)
          ^long b1 (if (< (inc p) n) (bit-and (aget bs (inc p)) 0xff) 0)
          ^long fast (cond
                       (and (== b1 97) (< (+ p 4) n)
                            (== 109 (bit-and (aget bs (+ p 2)) 0xff))
                            (== 112 (bit-and (aget bs (+ p 3)) 0xff))
                            (== 59 (bit-and (aget bs (+ p 4)) 0xff)))
                       (+ 38 (* (+ p 5) 4294967296))
                       (and (== b1 108) (< (+ p 3) n)
                            (== 116 (bit-and (aget bs (+ p 2)) 0xff))
                            (== 59 (bit-and (aget bs (+ p 3)) 0xff)))
                       (+ 60 (* (+ p 4) 4294967296))
                       (and (== b1 103) (< (+ p 3) n)
                            (== 116 (bit-and (aget bs (+ p 2)) 0xff))
                            (== 59 (bit-and (aget bs (+ p 3)) 0xff)))
                       (+ 62 (* (+ p 4) 4294967296))
                       (and (== b1 113) (< (+ p 5) n)
                            (== 117 (bit-and (aget bs (+ p 2)) 0xff))
                            (== 111 (bit-and (aget bs (+ p 3)) 0xff))
                            (== 116 (bit-and (aget bs (+ p 4)) 0xff))
                            (== 59 (bit-and (aget bs (+ p 5)) 0xff)))
                       (+ 34 (* (+ p 6) 4294967296))
                       (and (== b1 110) (< (+ p 5) n)
                            (== 98 (bit-and (aget bs (+ p 2)) 0xff))
                            (== 115 (bit-and (aget bs (+ p 3)) 0xff))
                            (== 112 (bit-and (aget bs (+ p 4)) 0xff))
                            (== 59 (bit-and (aget bs (+ p 5)) 0xff)))
                       (+ 160 (* (+ p 6) 4294967296))
                       :else 0)]
      (if (pos? fast)
        (let [^long code (rem fast 4294967296)
              ^long end (quot fast 4294967296)
              ^jotdown.tree.Document d doc
              ^long start0 (.own-length d)
              ^long b base
              ^long f from
              ^long e0 edge]
          (let [^jotdown.tree.Buffer out (.own-buffer d)]
            (if (< code 0x80)
              (.append-byte out code)
              (.append-char out code)))
          (when (> p f)
            (.push d parent k-text (+ (+ b f) (* (+ b p) 4294967296))))
          (let [^long s1 (+ e0 start0)
                ^long e1 (+ e0 (.own-length d))]
            (.push d parent k-text (+ s1 (* e1 4294967296))))
          (set! pos end)
          (set! from end))
        (let [^jotdown.tree.Document d doc
              ^long start0 (.own-length d)
              ^long b base
              ^long f from
              ^long e0 edge]
          (if-let [end (entity/entity bs p (.own-buffer d))]
            (let [^long e2 end]
              (when (> p f)
                (.push d parent k-text (+ (+ b f) (* (+ b p) 4294967296))))
              (let [^long s1 (+ e0 start0)
                    ^long e1 (+ e0 (.own-length d))]
                (.push d parent k-text (+ s1 (* e1 4294967296))))
              (set! pos e2)
              (set! from e2))
            (set! pos (inc p)))))
      nil))
  (code [this]
    (let [^bytes bs text
          ^long p pos
          ^long run (scan/run-at bs p 96)
          ^long start (+ p run)
          ^Stacks s stacks
          ^longs ticks (.ticks-array s)
          ^long state runs
          ^long end (if (>= run runs-max)
                      -1
                      (let [skip? (cond
                                    (= state runs-unread)
                                    (do (scan/fill-longs ticks 0)
                                        (set! runs runs-some)
                                        false)
                                    (and (= state runs-all) (< (aget ticks run) start)) true
                                    :else false)]
                        (if skip?
                          -1
                          (let [^long found (scan/find-run bs start 96 run ticks)]
                            (if (< found 0)
                              (do (set! runs runs-all) -1)
                              found)))))
          ^long after (+ end run)
          ^boolean strip (and (>= end 0)
                              (or (== 32 (aget bs start)) (== 10 (aget bs start)))
                              (or (== 32 (aget bs (dec end))) (== 10 (aget bs (dec end))))
                              (scan/any-not-space-newline? bs start end))
          ^jotdown.tree.Document d doc
          ^long b base
          ^long f from
          ^long e0 edge
          ^long par parent]
      (if (< end 0)
        (set! pos start)
        (let [^long s0 (if strip (inc start) start)
              ^long e1 (if strip (dec end) end)]
          (when (> p f)
            (.push d par k-text (+ (+ b f) (* (+ b p) 4294967296))))
          (if (>= (scan/find-until bs s0 e1 10) 0)
            (let [^long start0 (.own-length d)]
              (lines-joined bs (.own-buffer d) s0 e1)
              (.push d par k-code (+ (+ e0 start0) (* (+ e0 (.own-length d)) 4294967296))))
            (.push d par k-code (+ (+ b s0) (* (+ b e1) 4294967296))))
          (set! pos after)
          (set! from after)))
      nil))
  (open [this ^long len]
    (let [^long at pos
          ^jotdown.tree.Document d doc
          ^long b base
          ^long f from
          ^long par parent]
      (when (> at f)
        (.push d par k-text (+ (+ b f) (* (+ b at) 4294967296))))
      (let [^long node (.push d par k-text (+ (+ b at) (* (+ b (+ at len)) 4294967296)))]
        (set! apart 1)
        (set! pos (+ at len))
        (set! from (+ at len))
        (let [^long at2 bracket-count
              ^long image (if (== len 2) 1 0)
              ^longs brackets0 brackets
              ^longs bs (if (>= (* (inc at2) b-size) (alength brackets0))
                          (let [^longs grown (Arrays/copyOf brackets0 (* b-size (max stack-room (* 2 (inc at2)))))]
                            (set! brackets grown)
                            (set! (.brackets stacks) grown)
                            grown)
                          brackets0)
              ^long dcount delim-count
              ^long base0 (* at2 b-size)]
          (when (pos? at2)
            (aset bs (+ (* (dec at2) b-size) b-followed) 1))
          (aset bs base0 node)
          (aset bs (+ base0 b-image) image)
          (aset bs (+ base0 b-delim) (if (zero? dcount) no (dec dcount)))
          (aset bs (+ base0 b-at) (+ at len))
          (aset bs (+ base0 b-followed) 0)
          (set! bracket-count (inc at2))
          (set! live (+ live (if (zero? image) 1 0))))))
    nil)
  (bare [this]
    (let [^long here pos
          ^bytes bs text
          ^long c (aget bs here)
          ^long scheme (if (== c 119)
                         0
                         (cond
                           (and (>= here 5)
                                (== 104 (aget bs (- here 5)))
                                (== 116 (aget bs (- here 4)))
                                (== 116 (aget bs (- here 3)))
                                (== 112 (aget bs (- here 2)))
                                (== 115 (aget bs (dec here)))) 5
                           (and (>= here 4)
                                (== 104 (aget bs (- here 4)))
                                (== 116 (aget bs (- here 3)))
                                (== 116 (aget bs (- here 2)))
                                (== 112 (aget bs (dec here)))) 4
                           (and (>= here 3)
                                (== 102 (aget bs (- here 3)))
                                (== 116 (aget bs (- here 2)))
                                (== 112 (aget bs (dec here)))) 3
                           :else 0))]
      (if (and (zero? scheme) (not= c 119))
        (set! pos (inc here))
        (let [^long at (- here scheme)
              ^long last (if (pos? at) (bit-and 0xff (aget bs (dec at))) 32)
              ^long prefix (if (pos? scheme) (+ scheme 3) 4)
              starts (if (pos? scheme)
                       (let [angle (or (== last 60)
                                       (and (>= at 4)
                                            (== 38 (aget bs (- at 4)))
                                            (== 108 (aget bs (- at 3)))
                                            (== 116 (aget bs (- at 2)))
                                            (== 59 (aget bs (dec at)))))]
                         (and (not (or (<= 65 last 90) (<= 97 last 122))) (not angle)))
                       (or (== last 32) (== last 9) (== last 10)
                           (== last 13) (== last 11) (== last 12)
                           (== last 42) (== last 95) (== last 126) (== last 40)))
              ^long end (if (and starts (zero? live))
                          (scan/address-end bs at prefix)
                          at)]
          (if (<= end (+ at prefix))
            (set! pos (inc here))
            (let [^long b base
                  ^long f from]
              (when (> at f)
                (.push doc parent k-text (+ (+ b f) (* (+ b at) 4294967296))))
              (set! pos at)
              (set! from at)
              (let [^long src-s (+ b at)
                    ^long src-e (+ b end)
                    ^long e0 edge
                    ^jotdown.tree.Document d doc
                    ^long par parent]
                (if (zero? scheme)
                  (let [^long start0 (.own-length d)]
                    (let [^jotdown.tree.Buffer out (.own-buffer d)]
                      (.append-bytes out b-http-prefix 0 7)
                      (.append-bytes out bs at end))
                    (let [^long node (.push d par k-link (+ b (* b 4294967296)))]
                      (.set-extra d node (+ e0 start0) (+ e0 (.own-length d)))
                      (.push d node k-text (+ src-s (* src-e 4294967296)))))
                  (let [^long node (.push d par k-link (+ b (* b 4294967296)))]
                    (.set-extra d node src-s src-e)
                    (.push d node k-text (+ src-s (* src-e 4294967296)))))
                (set! pos end)
                (set! from end)))))))
    nil)
  (inline-link [this ^long at]
    (let [^bytes bs text
          ^long n (alength bs)
          ^long spaced0 (link/spnl bs (inc at) n)
          ^long d (link/destination bs spaced0 n)]
      (if (< d 0)
        -1
        (let [^long angle (quot d 4294967296)
              ^long dest-end (- (rem d 4294967296) 1)
              ^long dest-start (+ spaced0 angle)
              ^long dest-after (+ dest-end angle)
              ^long spaced (link/spnl bs dest-after n)
              ^long t (if (> spaced dest-after) (long (or (link/title bs spaced n) -1)) -1)
              ^long end (link/spnl bs (if (>= t 0) (inc t) spaced) n)]
          (if (not= 41 (scan/byte-of bs end))
            -1
            (let [^jotdown.tree.Document d0 doc
                  ^long b base
                  ^long e0 edge]
              (if (entity/escaped bs dest-start dest-end)
                (let [^long start0 (.own-length d0)]
                  (entity/unescape bs dest-start dest-end (.own-buffer d0))
                  (set! link-ds (+ e0 start0))
                  (set! link-de (+ e0 (.own-length d0))))
                (do (set! link-ds (+ b dest-start))
                    (set! link-de (+ b dest-end))))
              (if (>= t 0)
                (let [^long ts (inc spaced) ^long te t]
                  (if (entity/escaped bs ts te)
                    (let [^long start0 (.own-length d0)]
                      (entity/unescape bs ts te (.own-buffer d0))
                      (set! link-ts (+ e0 start0))
                      (set! link-te (+ e0 (.own-length d0))))
                    (do (set! link-ts (+ b ts))
                        (set! link-te (+ b te)))))
                (set! link-ts -1))
              (inc end)))))))
  (named [this ^long opener ^long start]
    (let [^bytes bs text
          ^longs brs brackets
          label (link/label-end bs (inc start))
          key (cond
                (and label (> (- label start) 3))
                (String. ^bytes (Arrays/copyOfRange bs (+ start 2) (dec label)))
                (or (nil? label) (<= (- label start) 3))
                (when (zero? (aget brs (+ (* opener b-size) b-followed)))
                  (String. ^bytes (Arrays/copyOfRange bs (aget brs (+ (* opener b-size) b-at)) start)))
                :else nil)]
      (if-let [definition (when key (refs/get-def refs key))]
        (let [dest (:dest definition)
              title (:title definition)]
          (set! link-ds (nth dest 0))
          (set! link-de (nth dest 1))
          (if title
            (do (set! link-ts (nth title 0))
                (set! link-te (nth title 1)))
            (set! link-ts -1))
          (if label (long label) (inc start)))
        -1)))
  (close [this]
    (let [^long start0 pos]
      (if (zero? bracket-count)
        (set! pos (inc start0))
        (let [^long at (dec bracket-count)
              ^long image (aget brackets (+ (* at b-size) b-image))
              active (or (== 1 image) (>= at spent))
              _ (do (set! bracket-count at)
                    (set! live (- live (if (and active (zero? image)) 1 0)))
                    (set! spent (min spent at)))
              ^long at2 at
              ^long b0 (* at2 b-size)
              ^long end (if-not active
                          -1
                          (let [^long e (if (== 40 (scan/byte-of text (inc start0)))
                                          (.inline-link this (inc start0))
                                          -1)]
                            (cond
                              (>= e 0) e
                              (== 1 has-defs) (.named this at2 start0)
                              :else -1)))]
          (if (< end 0)
            (set! pos (inc start0))
            (let [^jotdown.tree.Document d doc
                  image? (= 1 image)
                  ^long node (.make d (if image? k-image k-link) 0 0)
                  ^long opener-node (aget brackets (+ b0 b-node))
                  ^long opener-delim (aget brackets (+ b0 b-delim))
                  ^long ds link-ds
                  ^long de link-de
                  ^long ts link-ts
                  ^long te link-te
                  ^long b base
                  ^long f from
                  ^long par parent]
              (.set-extra d node ds de)
              (when (>= ts 0)
                (.set-num d node (.push-title d ts te)))
              (when (> start0 f)
                (let [^long s1 (+ b f)
                      ^long e1 (+ b start0)]
                  (.push d par k-text (+ s1 (* e1 4294967296)))))
              (.adopt d node opener-node tree/none)
              (.insert-after d opener-node node)
              (.unlink d opener-node)
              (.process this opener-delim)
              (when-not image?
                (set! spent bracket-count)
                (set! live 0))
              (set! pos end)
              (set! from end)))))))

  )

;; ---- Reading the text --------------------------------------------------------

(defn- span
  "A cut of the text, in the document's addresses, as `[start end]`."
  [^Inline in ^long start end]
  [(+ (.base in) start) (+ (.base in) end)])

(defn- push
  "A node at the text's `start` to `end`, in the document's addresses."
  [^Inline in kept ^long start ^long end]
  (.push-node in kept start end))

(defn- push-abs
  "A node at `start` to `end`, already in the document's addresses."
  [^Inline in kept ^long start ^long end]
  (.push-abs-node in kept start end))

(defn- flush-text
  "The text read so far and not yet a node, up to `end`, as a text node."
  [^Inline in ^long end]
  (let [from (.from in)]
    (when (> end from)
      (.push-node in k-text from end))))

(defn- moved
  "What comes next starts at `to`."
  [^Inline in ^long to]
  (set! (.pos in) to)
  (set! (.from in) to))

(defn- written
  "Text this pass writes itself: where it is among the document's addresses."
  [^Inline in write]
  (let [^jotdown.tree.Document doc (.document in)
        start (.own-length doc)]
    (write (.own-buffer doc))
    [(+ (.edge in) start) (+ (.edge in) (.own-length doc))]))

(defn- decoded
  "A cut of the text with its escapes and references decoded: the source's own
  place when it has none."
  [^Inline in ^long start end]
  (if (entity/escaped (.source in) start end)
    (written in (fn [^jotdown.tree.Buffer out] (entity/unescape (.source in) start end out)))
    (span in start end)))

(defn- skip-spaces
  [^Inline in ^long at]
  (let [^bytes text (.source in)
        n (alength text)]
    (loop [at at]
      (if (and (< at n) (scan/is-space (aget text at)))
        (recur (inc at))
        at))))

(defn- skip-blanks
  [^bytes text ^long from ^long to]
  (loop [i from]
    (if (and (< i to) (or (== 32 (aget text i)) (== 9 (aget text i))))
      (recur (inc i))
      i)))



(defn- backslash
  [^Inline in]
  (let [^bytes text (.source in)
        next (if (< (inc (.pos in)) (alength text)) (aget text (inc (.pos in))) 0)]
    (cond
      (= next 0) (set! (.pos in) (inc (.pos in)))
      (== next 10)
      (do (flush-text in (.pos in))
          (push in k-hard-break (.pos in) (.pos in))
          (moved in (skip-spaces in (+ (.pos in) 2))))
      ;; The escaped character starts the next run of text, as itself.
      (scan/is-ascii-punct next)
      (do (flush-text in (.pos in))
          (set! (.from in) (inc (.pos in)))
          (set! (.pos in) (+ (.pos in) 2)))
      :else (set! (.pos in) (inc (.pos in))))))



(defn- lines-joined
  "`text` from `start` to `end` with each line ending a space and the next
  line's indent the block's, not the code's, onto `out`."
  [^bytes text ^jotdown.tree.Buffer out ^long start ^long end]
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
  where the last run of each length was seen, and the pass's state how far the
  text is known. Sets the state, `dollar?` choosing which."
  [^Inline in ^bytes text ^long mark ^long run ^long start ^longs last dollar?]
  (let [state (if dollar? (.dollar-runs in) (.runs in))]
    (if (>= run runs-max)
      -1
      (let [skip? (cond
                    (= state runs-unread) (do (scan/fill-longs last 0)
                                              (if dollar? (set! (.dollar-runs in) runs-some) (set! (.runs in) runs-some))
                                              false)
                    ;; Known to the end, and the last run of this length was before `start`.
                    (and (= state runs-all) (< (aget last run) start)) true
                    :else false)]
        (if skip?
          -1
          (let [found (scan/find-run text start mark run last)]
            (if (< found 0)
              (do (if dollar? (set! (.dollar-runs in) runs-all) (set! (.runs in) runs-all))
                  -1)
              found)))))))



;; ---- Emphasis ----------------------------------------------------------------



;; ---- Links and images ---------------------------------------------------------

(defn- links-open?
  "Whether the text being read is inside a `[` that may still open a link."
  [^Stacks s]
  (pos? (.live s)))



(defn- spend
  "Every `[` on the stack is spent: a link's text holds no other link."
  [^Stacks s]
  (.spend-all s))





(defn- link-node
  "A link whose text is its address: `text-s` to `text-e` is shown, `dest-s` to
  `dest-e` where it leads, `[dest-s dest-e text-s text-e]` in the document's
  addresses; `end` where the link ends in the text."
  [^Inline in ^long dest-s ^long dest-e ^long text-s ^long text-e ^long end]
  (flush-text in (.pos in))
  (let [node (push in k-link 0 0)]
    (.set-extra (.document in) node dest-s dest-e)
    (.push (.document in) node k-text (tree/pack-span text-s text-e))
    (moved in end)))







(defn- angle
  [^Inline in]
  (let [at (.pos in)
        ^bytes text (.source in)
        n (alength text)
        base (.base in)]
    (when-not (component in)
      (if-let [end (auto/uri-end text at n)]
        (link-node in (+ base (inc at)) (+ base (dec end)) (+ base (inc at)) (+ base (dec end)) end)
        (if-let [end (auto/email-end text at n)]
          (let [address (String. ^bytes (Arrays/copyOfRange text (inc at) (dec end)))
                [ds de] (written in (fn [^jotdown.tree.Buffer out] (.append-string out "mailto:") (.append-string out address)))]
            (link-node in ds de (+ base (inc at)) (+ base (dec end)) end))
          (if-let [end (tag/html text at n)]
            (do (flush-text in at)
                (push in k-html at end)
                (moved in end))
            (set! (.pos in) (inc (.pos in)))))))))

;; ---- Formulas -------------------------------------------------------------------

(defn- is-padded
  "Whether a formula has a space at each end and something else between."
  [^bytes latex ^long from ^long to]
  (and (> (- to from) 2)
       (== 32 (aget latex from))
       (== 32 (aget latex (dec to)))
       (some #(not (or (== 32 (aget latex %)) (== 9 (aget latex %)))) (range from to))))

(defn- formula-span
  "The formula's LaTeX: a line ending a space, the next line's indent the block's,
  and one space of padding at each end left out."
  [^Inline in ^long start end]
  (let [^bytes text (.source in)
        sp (if (>= (scan/find-until text start end 10) 0)
             (written in (fn [^jotdown.tree.Buffer out] (lines-joined text out start end)))
             (span in start end))
        padded (if (= (+ (.base in) start) (first sp))
                 (is-padded text start end)
                 (let [^jotdown.tree.Document doc (.document in)
                       ^jotdown.tree.Buffer buf (.own-buffer doc)
                       ^bytes own (.slice buf
                                          (- (first sp) (.edge in)) (- (second sp) (.edge in)))]
                   (is-padded own 0 (alength own))))]
    (if padded
      [(inc (first sp)) (dec (second sp))]
      sp)))

(defn- math
  [^Inline in]
  (let [^bytes text (.source in)
        run (scan/run-at text (.pos in) 36)
        start (+ (.pos in) run)
        end (if (> run 1)
              (closer in text 36 run start (.dollars-array (.stack in)) true)
              (cond
                (dollars/opens? text (.pos in)) (single in start)
                (dollars/opens-priced? text (.pos in)) (let [end (single in start)]
                                                         (if (and (>= end 0) (dollars/math-sign? text start end))
                                                           end -1))
                :else -1))]
    (if (< end 0)
      (set! (.pos in) start)
      (do (flush-text in (.pos in))
          (let [[fs fe] (formula-span in start end)]
            (push-abs in k-math fs fe))
          (moved in (+ end run))))))

(defn- bracketed
  "`\\(…\\)`, where formulas are read and it looks like one: whether it was taken."
  [^Inline in]
  (let [^bytes text (.source in)
        start (+ (.pos in) 2)
        end (when (or (= marks-math (.marks in)) (= marks-widgets (.marks in)))
              (formula/bracket-end text start 41))
        looks (when end
                (formula/looks (String. ^bytes (Arrays/copyOfRange text start end)) false false))]
    (if-not looks
      false
      (let [r (scan/trimmed text start end)
            start (scan/lo r)
            stop (scan/hi r)]
        (flush-text in (.pos in))
        (let [[fs fe] (formula-span in start stop)]
          (push-abs in k-math fs fe))
        (moved in (+ end 2))
        true))))

(defn- single
  "The single `$` that closes a formula opened before `start`, or -1. The text is
  read to its end for one at most once: a closer found is taken, and none found
  holds for every `$` after."
  [^Inline in start]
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
  [^Inline in ^long at]
  (and (not (notes/none? (.footnotes in)))
       (== 94 (scan/byte-of (.source in) at))))

(defn- footnote-ref
  "The reference at the `[`: where its `]` is, and the footnote's number."
  [^Inline in]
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
  [^Inline in]
  (if-let [[end number] (footnote-ref in)]
    (do (flush-text in (.pos in))
        (let [^jotdown.tree.Document doc (.document in)
              node (push in k-footnote-ref (+ (.pos in) 2) end)]
          (.set-num doc node number))
        (moved in (inc end)))
    (.open in 1)))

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
  [^bytes text ^long open]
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
  [^bytes text ^long from ^long limit first?]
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
  [^bytes text ^long from ^long to]
  (let [^String word (String. ^bytes (Arrays/copyOfRange text from to))]
    (some (fn [[i hue]]
            (when (.equalsIgnoreCase word ^String hue)
              (inc i)))
          (map-indexed vector palette))))

(defn- look
  "The span's look from its list at `at` (`{.blue .mark}`, `{blue}`,
  `{color=blue}`): its hue's place in the palette from 1 (0 for none), whether it
  is marked, and where the list ends."
  [^bytes text ^long at]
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
                       (or mark (let [^String s (String. ^bytes (Arrays/copyOfRange text name-start name-end))]
                                  (.equalsIgnoreCase s "mark"))))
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
  [^Inline in parent ^long start ^long end]
  (let [^jotdown.tree.Document doc (.document in)
        sub (Arrays/copyOfRange (.source in) start end)
        ^Stacks st (stacks)]
    (.run (Inline. doc (.definitions in) (.footnotes in) st sub
                  (+ (.base in) start) (.edge in) parent (.stops in) (.widgets in)
                  (.marks in) 0 0 runs-unread runs-unread no-single-none 0 0 (inc (.depth in)) -1
                  0 0 -1 -1
                  (.delims-array st) 0 (.brackets-array st) 0 0 0
                  (.has-defs in)))))

(defn- find-span-end
  "Where the next `]{` is, from `at` on, or -2 when there is none."
  [^bytes text ^long at]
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
  [^Inline in]
  (let [at (.pos in)
        ^bytes text (.source in)]
    (if (or (nil? (.widgets in))
            (not (:colors (.widgets in)))
            (>= (.depth in) deepest)
            (== 33 (scan/byte-of text (inc at))))
      false
      ;; Many `[` cost one search: where the next `]{` is is kept.
      (let [next (if (and (not= -1 (.spans in)) (>= (.spans in) at))
                   (.spans in)
                   (let [found (find-span-end text at)]
                     (set! (.spans in) found)
                     found))
            close (when (not= next -2) (bracket-close text at))]
        (if (or (nil? close) (not= 123 (scan/byte-of text (inc close))))
          false
          (if-let [[hue mark end] (look text (inc close))]
            (do (flush-text in at)
                (let [^jotdown.tree.Document doc (.document in)
                      node (push in (if mark k-color-mark k-color) at at)]
                  (.set-num doc node hue)
                  (nested in node (inc at) close))
                (moved in end)
                true)
            false))))))

(defn- value
  "`{expression}` inside a component: its value. Anywhere else a `{` is a
  character."
  [^Inline in]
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
          (push in k-value (inc at) close)
          (moved in (inc close)))
      (set! (.pos in) (inc (.pos in))))))

(defn- component
  "`<badge color=green>A2</badge>`: a component in a line, up to its own closing
  tag. Whether it was one."
  [^Inline in]
  (let [at (.pos in)
        widgets (.widgets in)]
    (if (or (nil? widgets) (>= (.depth in) deepest))
      false
      (let [^bytes text (.source in)
            n (alength text)
            rest (Arrays/copyOfRange text at n)
            ^String name (wtags/opener rest (:inlines widgets))]
        (if (nil? name)
          false
          (let [[tag-abs alone] (wtags/opening-tag text at (min n (+ at reach)))]
            (if (nil? tag-abs)
              false
              (let [[inner-start inner-end end]
                    (if alone
                      [tag-abs tag-abs tag-abs]
                      (let [close (wtags/line (wtags/scan-of name) text at n)
                            end (or close n)
                            name-bytes (.getBytes ^String name)
                            closer (when close
                                     ;; The last `</` followed by the name, as `rmatch_indices`
                                     ;; finds it, as a place in the component.
                                     (loop [found (- end 2)]
                                       (cond
                                         (< found at) nil
                                         (and (== 60 (aget text found)) (== 47 (aget text (inc found)))
                                              (scan/starts-with? text (+ found 2) name-bytes)) found
                                         :else (recur (dec found)))))]
                        [tag-abs (max tag-abs (or closer end)) end]))]
                (flush-text in at)
                (let [^jotdown.tree.Document doc (.document in)
                      node (push in k-component at tag-abs)]
                  (.set-extra doc node
                              (+ (.base in) at 1)
                              (+ (.base in) at 1 (alength (.getBytes ^String name))))
                  (when (> inner-end inner-start)
                    (nested in node inner-start inner-end)))
                (moved in end)
                true))))))))

;; ---- Every block read --------------------------------------------------------

(defn- has-inlines?
  "Whether a block's text is read into inlines."
  [^jotdown.tree.Document doc ^long id]
  (let [tag (.tag doc id)]
    (and (not= tree/none (.parent doc id))
         (or (= tag t-paragraph) (= tag t-heading) (= tag t-row)))))

(defn- length-of
  [^jotdown.tree.Document doc ^long id]
  (max 0 (- (.span-end doc id) (.span-start doc id))))

(defn- end-of
  "Where the blocks of `node` end among those the block pass made: its last one,
  the last of that and so on was made last, as a block holds only what came
  while it was open."
  [^jotdown.tree.Document doc ^long node]
  (loop [last node]
    (let [child (.last doc last)]
      (if (= child tree/none)
        (inc last)
        (recur child)))))

(defn- escaped-pipe?
  "Whether `text` from `start` to `end` holds a backslash and a pipe."
  [^bytes text ^long start ^long end]
  (loop [i start]
    (if (< i end)
      (if (and (== 92 (aget text i)) (< (inc i) end) (== 124 (aget text (inc i))))
        true
        (recur (inc i)))
      false)))

(deftype Walk [^jotdown.tree.Document doc definitions footnotes ^Stacks stacks
               ^long flags ^long marks ^longs table widgets
               ^jotdown.tree.Buffer old ^long edge
               ^:unsynchronized-mutable ^long spare
               ^:unsynchronized-mutable ^longs cells]
  Object
  (document [this] doc)
  (definitions [this] definitions)
  (footnotes [this] footnotes)
  (stack [this] stacks)
  (table [this] table)
  (widgets [this] widgets)
  (old-buffer [this] old)
  (cut [this ^long start ^long end]
    (let [^bytes source (.source-bytes doc)
          ^long edge0 (alength source)]
      (if (< start edge0)
        (Arrays/copyOfRange source start (min end edge0))
        (let [^long from (- start edge0)
              ^long to (max 0 (- end edge0))]
          (if (<= from to)
            (.slice old from to)
            (byte-array 0))))))
  (inlines [this ^long parent ^long start ^long end]
    (let [^jotdown.tree.Document d doc
          ^bytes source (.source-bytes d)
          ^long src-len (alength source)]
      (if (and (< start src-len) (<= end src-len))
        (let [^long r (scan/trimmed source start end)
              ^long from (scan/lo r)
              ^long to (scan/hi r)]
          (if (< from to)
            (let [^long first (scan/stop-until source from to table)]
              (if (< first 0)
                (.push d parent k-text (+ from (* to 4294967296)))
                (let [^bytes trimmed (Arrays/copyOfRange source from to)]
                  (.text-in this parent trimmed (+ from (* (+ 1 (- first from)) 4294967296))))))
            nil))
        (let [^bytes text (.cut this start end)
              ^long len (alength text)
              ^long r (scan/trimmed text 0 len)
              ^long from (scan/lo r)
              ^long to (scan/hi r)
              ^bytes trimmed (if (and (zero? from) (== to len))
                               text
                               (Arrays/copyOfRange text from to))]
          (.text-in this parent trimmed (+ start from))))))
  (text-in [this ^long parent ^bytes bytes ^long base-first]
    (let [^jotdown.tree.Document d doc
          ^longs tbl table
          ^long base (rem base-first 4294967296)
          ^long fhi (quot base-first 4294967296)
          ^long first (if (pos? fhi) (dec fhi) (scan/stop bytes 0 tbl))]
      (if (< first 0)
        (when (pos? (alength bytes))
          (let [^long s0 base
                ^long e0 (+ base (alength bytes))]
            (.push d parent k-text (+ s0 (* e0 4294967296)))))
        (let [^Inline in (Inline. d definitions footnotes stacks bytes base edge parent tbl widgets
                                  marks first 0 runs-unread runs-unread no-single-none 0 0 0 -1
                                  0 0 -1 -1
                                  (.delims-array stacks) 0 (.brackets-array stacks) 0 0 0
                                  (if (refs/none? definitions) 0 1))]
          (.run in)))))
  (paragraph [this ^long node ^long span made]
    (let [^jotdown.tree.Document d doc
          ^longs ns (.nodes-array d)
          ^long start (rem span 4294967296)
          ^long end (quot span 4294967296)
          ^long at (* node 11)
          ^long parent (aget ns (+ at 6))
          ^long above (bit-and (aget ns (* parent 11)) 0xff)
          ^long flags0 flags]
      (if (not= -1 (aget ns (+ at 7)))
        (.inlines this node start end)
        (if (and (not (zero? (bit-and flags0 2))) (= above t-quote))
          (let [^bytes source (.source-bytes d)
                ^long edge (alength source)
                in-source (<= end edge)
                ^bytes bytes (if in-source source (.bytes-array old))
                ^long from (if in-source start (- start edge))
                ^long len (- end start)
                ^long taken (forms/marker d parent node bytes from len start made)]
            (when (not= tree/none (.parent d node))
              (.inlines this node (+ start taken) end)))
          (let [^long start0 (if (and (not (zero? (bit-and flags0 1))) (= above t-item))
                               (let [^bytes source (.source-bytes d)
                                     ^long edge (alength source)
                                     in-source (<= end edge)
                                     ^bytes buf (if in-source source (.bytes-array old))
                                     ^long sh (if in-source 0 edge)
                                     ^long len (- end start)]
                                 (if (and (>= len 4)
                                          (== 91 (aget buf (- start sh)))
                                          (== 93 (aget buf (- (+ start 2) sh)))
                                          (scan/is-blank (aget buf (- (+ start 3) sh))))
                                   (let [^long c1 (bit-and (aget buf (- (inc start) sh)) 0xff)
                                         ^long task (cond (== c1 32) 1
                                                          (or (== c1 120) (== c1 88)) 2
                                                          :else 0)]
                                     (if (pos? task)
                                       (do (.set-kind d parent (+ t-item (* task 256)))
                                           (+ start 3))
                                       start))
                                   start))
                               start)]
            (.inlines this node start0 end))))))
  (row [this ^long node ^long start ^long end]
    (let [^jotdown.tree.Document d doc
          ^bytes source (.source-bytes d)
          ^long edge (alength source)
          in-source? (and (<= 0 start) (< start edge) (<= end edge))
          ^bytes text (if in-source? source (.cut this start end))
          ^long from (if in-source? start 0)
          ^long to (if in-source? end (alength text))
          ^long offset start
          ^longs ns0 (.nodes-array d)
          ^long at0 (* node 11)
          ^long table-id (aget ns0 (+ at0 6))
          ^long first (aget ns0 (+ (* table-id 11) 5))
          ^long columns (aget ns0 (+ (* table-id 11) 3))
          aligns (.aligns-vector d)
          ^long need (+ 2 (* 2 (inc (quot (- to from) 2))))
          ^longs cells0 cells
          ^longs out (if (and cells0 (>= (alength cells0) need))
                       cells0
                       (let [^longs grown (long-array need)]
                         (set! cells grown)
                         grown))
          ^long cell-count (table/cells-into text from to out)
          ^long pushed (loop [^long i 0]
                         (if (and (< i cell-count) (< i columns))
                           (let [^long s0 (aget out (* 2 i))
                                 ^long e0 (aget out (inc (* 2 i)))
                                 ^long kept (+ t-cell (* (nth aligns (+ first i)) 256))]
                             (.push d node kept (+ (- s0 from) (* (- e0 from) 4294967296)))
                             (recur (inc i)))
                           i))
          piped (if in-source?
                  (>= (scan/find-until source from to 92) 0)
                  (>= (scan/find text 0 92) 0))]
      (loop [^long cell (aget (.nodes-array d) (+ (* node 11) 9))]
        (when (not= cell tree/none)
          (let [^longs ns (.nodes-array d)
                ^long at (* cell 11)
                ^long cell-start (aget ns (+ at 1))
                ^long cell-end (aget ns (+ at 2))
                ^long next-cell (aget ns (+ at 8))
                ^long cs (+ from cell-start)
                ^long ce (+ from cell-end)
                ^long base (+ offset cell-start)]
            (aset ns (+ at 1) 0)
            (aset ns (+ at 2) 0)
            (if (and piped (escaped-pipe? text cs ce))
              (let [^bytes cell-text (Arrays/copyOfRange text cs ce)
                    replaced (.getBytes (str/replace (String. ^bytes cell-text) "\\|" "|"))
                    ^long own-base (+ edge (.own-length d))]
                (.write-bytes d replaced 0 (alength replaced))
                (.text-in this cell replaced own-base))
              (if (< (scan/stop-until text cs ce table) 0)
                (when (< cs ce)
                  (.push d cell k-text (+ base (* (+ base (- ce cs)) 4294967296))))
                (let [^bytes cell-text (Arrays/copyOfRange text cs ce)]
                  (.text-in this cell cell-text base))))
            (recur next-cell))))
      (loop [^long column pushed]
        (when (and (< column columns) (pos? spare))
          (set! spare (dec spare))
          (.push d node (+ t-cell (* (nth aligns (+ first column)) 256)) 0)
          (recur (inc column))))
      nil))
  (blocks-in [this ^long from ^long to made]
    (let [^jotdown.tree.Document d doc]
      (loop [^long id from
             ^longs ns (.nodes-array d)]
        (when (< id to)
          (let [^long at (* id 11)
                ^long tag (bit-and (aget ns at) 0xff)
                ^long parent (aget ns (+ at 6))]
            (cond
              (= tag t-footnote) (recur (long (end-of d id)) ns)
              (and (not= parent tree/none)
                   (or (= tag t-paragraph) (= tag t-heading) (= tag t-row)))
              (let [^long start (aget ns (+ at 1))
                    ^long end (aget ns (+ at 2))]
                (cond
                  (= tag t-paragraph) (.paragraph this id (+ start (* end 4294967296)) made)
                  (= tag t-heading) (.inlines this id start end)
                  :else (.row this id start end))
                (recur (inc id) (.nodes-array d)))
              :else (recur (inc id) ns))))))))


(defn read
  "Every block of `doc` read into its inlines, in the order the blocks were read:
  a paragraph's and a heading's text, a table row's cells. A footnote's are read
  once the rest are, in the order the footnotes are first referred to, so a
  reference inside one is numbered after the text's own."
  [^jotdown.tree.Document doc definitions footnotes reads]
  (let [^jotdown.tree.Buffer old (.own-buffer doc)
        ^bytes source (.source-bytes doc)
        _ (.replace-own doc (tree/buffer (if (> (alength source) 4096)
                                           (min 8192 (quot (alength source) 8))
                                           0)))
        blocks (.node-count doc)
        ^Stacks stacks (stacks)
        gfm (:gfm reads)
        forms (:forms reads)
        math (:math reads)
        within (:within reads)
        ^long flags (+ (if gfm 1 0) (if forms 2 0) (if math 4 0) (if within 8 0))
        ^long marks (cond within marks-widgets
                           math marks-math
                           gfm marks-github
                           :else marks-commonmark)
        ^longs table (scan/stop-tables (nth [:commonmark :github :math :widgets] marks))
        ^Walk walk (Walk. doc definitions footnotes stacks flags marks table (:widgets reads)
                          old (+ (alength source) (.length old)) (alength source) nil)]
    ;; Room for the inlines: an estimate from the stops in the blocks' text.
    (let [est (tree/inline-estimate (.nodes-array doc) blocks source
                                    (.bytes-array old) (.length old)
                                    t-paragraph t-heading t-row)]
      (.reserve doc est))
    (let [made (atom [])]
      (.blocks-in walk 0 blocks made)
      ;; A footnote read may refer to more: the list is walked as it grows.
      (loop [told 0]
        (when-let [note (notes/told footnotes told)]
          (.blocks-in walk (inc note) (end-of doc note) made)
          (recur (inc told))))
      ;; What the block pass wrote comes first, then what this pass wrote.
      (let [^jotdown.tree.Buffer written (.own-buffer doc)]
        (if (zero? (.length written))
          (.replace-own doc old)
          (do (.room-for old (.length written))
              (.append-bytes old (.slice written 0 (.length written)) 0 (.length written))
              (.replace-own doc old))))
      (forms/labels doc made)
      (notes/gather! footnotes doc)
      doc)))
