(ns jotdown.blocks
  "The block pass: a document read line by line into its blocks, by the
  algorithm of the CommonMark specification. Each line is matched against the
  blocks still open (a quote's `>`, a list item's indent), then tried as the
  start of a new block, then added to the block it belongs to. A paragraph's
  text is kept as written: the inline pass reads it once the whole document is
  known, since a link can refer to a definition further down.

  What only this pass knows of a block (whether it is open, its first and last
  line, its kind of data) sits beside the arena, in one array of eight slots a
  node. The pass's state is a `Blocks`: where it is in its line are `^long`
  fields, which read as fast as locals; its text and document are reached
  through methods."
  (:refer-clojure :exclude [read])
  (:require [clojure.string :as str]
            [jotdown.blocks.html :as html-blocks]
            [jotdown.blocks.table :as table]
            [jotdown.entity :as entity]
            [jotdown.formula :as formula]
            [jotdown.notes :as notes]
            [jotdown.refs :as refs]
            [jotdown.scan :as scan]
            [jotdown.tag :as tag]
            [jotdown.tree :as tree]
            [jotdown.widgets.tags :as wtags])
  (:import [java.util Arrays]))

;; ---- What the pass keeps beside each node ----------------------------------

(def ^:private info-open 0)
(def ^:private info-filled 1)
(def ^:private info-start-line 2)
(def ^:private info-end-line 3)
(def ^:private info-tag 4)
(def ^:private info-a 5)
(def ^:private info-b 6)
(def ^:private info-c 7)
(def ^:private info-size 8)

;; What a block holds that its kind does not say.
(def ^:private data-none 0)
(def ^:private data-list 1)      ; a: bullet, b: delimiter
(def ^:private data-item 2)      ; a: indent
(def ^:private data-fence 3)     ; a: mark, b: length, c: indent
(def ^:private data-indented 4)
(def ^:private data-note 5)
(def ^:private data-html 6)      ; a: kind (1-7 HTML, 8 component, 9 logic)

;; What reading a line learned of its first `>`.
(def ^:private angle-unknown 0)
(def ^:private angle-none 1)
(def ^:private angle-at 2)

(def ^:private t-document (tree/kind-tags :document))
(def ^:private t-paragraph (tree/kind-tags :paragraph))
(def ^:private t-quote (tree/kind-tags :quote))
(def ^:private t-list (tree/kind-tags :list))
(def ^:private t-item (tree/kind-tags :item))
(def ^:private t-code-block (tree/kind-tags :code-block))
(def ^:private t-html-block (tree/kind-tags :html-block))
(def ^:private t-table (tree/kind-tags :table))
(def ^:private t-footnote (tree/kind-tags :footnote))

(declare finalize start definitions tight item table footnote
         trim-code formula-block unlink-emptied parted text-bytes)

;; The pass's state.
(deftype Blocks [^bytes source doc ^:unsynchronized-mutable ^longs info
                 defs-atom notes-atom reads-map ^:unsynchronized-mutable scan
                 ^:unsynchronized-mutable ^long tip
                 ^:unsynchronized-mutable ^long old-tip
                 ^:unsynchronized-mutable ^long last-matched
                 ^:unsynchronized-mutable ^long number
                 ^:unsynchronized-mutable ^long end
                 ^:unsynchronized-mutable ^long offset
                 ^:unsynchronized-mutable ^long column
                 ^:unsynchronized-mutable ^long next
                 ^:unsynchronized-mutable ^long next-column
                 ^:unsynchronized-mutable ^long indent
                 ^:unsynchronized-mutable ^long blank
                 ^:unsynchronized-mutable ^long partial-tab
                 ^:unsynchronized-mutable ^long angle
                 ^:unsynchronized-mutable ^long angle-at
                 ^:unsynchronized-mutable ^long logic]
  Object
  (source [this] source)
  (document [this] doc)
  (info-array [this] info)
  (definitions [this] defs-atom)
  (footnotes [this] notes-atom)
  (reads [this] reads-map))

(defn- info-at
  "^longs slot `slot` of the block `node`."
  [^longs info node slot]
  (aget info (+ (* node info-size) slot)))

(defn- set-info
  [^longs info node slot value]
  (aset info (+ (* node info-size) slot) value))

;; ---- The cursor --------------------------------------------------------------

(defn- byte-at
  "The byte at `at`, or 0 past the line's end. A NUL in the text itself is no
  marker of any block, so it reads as the text it is."
  [^bytes bytes end at]
  (if (< at end) (aget bytes at) 0))

(defn- find-next-nonspace
  [b]
  (let [end (.end b)
        ^bytes bytes (.source b)]
    (loop [next (.offset b)
           column (.column b)]
      (let [c (if (< next end) (aget bytes next) 0)]
        (cond
          (== c 32) (recur (inc next) (inc column))
          (== c 9) (recur (inc next) (+ column (- 4 (rem column 4))))
          :else (do (set! (.blank b) (if (>= next end) 1 0))
                    (set! (.next b) next)
                    (set! (.next-column b) column)
                    (set! (.indent b) (- column (.column b)))))))))

(defn- advance-next-nonspace
  [b]
  (set! (.offset b) (.next b))
  (set! (.column b) (.next-column b))
  (set! (.partial-tab b) 0))

(defn- advance
  "Past `count` characters, or that many columns when `columns`."
  [b count columns]
  (let [end (.end b)
        ^bytes bytes (.source b)]
    (loop [left count]
      (when (and (pos? left) (< (.offset b) end))
        (if (== 9 (aget bytes (.offset b)))
          (let [to-tab (- 4 (rem (.column b) 4))]
            (if columns
              (let [partial (> to-tab left)
                    step (min to-tab left)]
                (set! (.partial-tab b) (if partial 1 0))
                (set! (.column b) (+ (.column b) step))
                (when-not partial (set! (.offset b) (inc (.offset b))))
                (recur (- left step)))
              (do (set! (.partial-tab b) 0)
                  (set! (.column b) (+ (.column b) to-tab))
                  (set! (.offset b) (inc (.offset b)))
                  (recur (dec left)))))
          (do (set! (.partial-tab b) 0)
              (set! (.offset b) (inc (.offset b)))
              (set! (.column b) (inc (.column b)))
              (recur (dec left))))))))

(defn- advance-to-end
  [b]
  (set! (.offset b) (.end b))
  (set! (.partial-tab b) 0))

;; ---- Adding the line to a block ---------------------------------------------

(defn- joins
  "Whether a line at `start` goes on a text that ends at `end` in the source:
  right after it, or after an indent a paragraph drops anyway."
  [b doc info node end start]
  (or (== end start)
      (and (< end start)
           (== (.tag doc node) t-paragraph)
           (let [^bytes bytes (.source b)]
             (every? #(scan/is-space (aget bytes %)) (range end start))))))

(defn- own
  "The text of `node` moved to the end of the document's own text, where it can
  grow."
  [b node]
  (let [doc (.document b)
        ^bytes bytes (.source b)
        ^longs info (.info-array b)
        edge (alength bytes)
        _ (.room doc)
        tail (+ edge (.own-length doc))
        start (.span-start doc node)
        end (.span-end doc node)
        filled (info-at info node info-filled)]
    (set-info info node info-filled 1)
    (when-not (and (= filled 1) (== end tail) (>= start edge))
      (when (= filled 1)
        (if (< start edge)
          (.write-source doc start end)
          (.write-own doc (- start edge) (- end edge))))
      (let [end (+ edge (.own-length doc))]
        (.set-span doc node tail end)))))

(defn- add-line
  "The rest of the line added to the tip, with its line ending. The text stays
  a cut of the source while its lines follow each other there; a line that does
  not (a quote's `>` came before it, a tab was half taken) moves the text into
  the document's own."
  [b]
  (let [tip (.tip b)
        doc (.document b)
        ^bytes bytes (.source b)
        ^longs info (.info-array b)
        edge (alength bytes)
        pad (if (= 1 (.partial-tab b))
              (do (set! (.offset b) (inc (.offset b)))
                  (- 4 (rem (.column b) 4)))
              0)
        start (min (.offset b) (.end b))
        end (.end b)
        span-start (.span-start doc tip)
        span-end (.span-end doc tip)
        filled (info-at info tip info-filled)
        kind (.tag doc tip)
        ;; The text's last line may have no ending: a paragraph and an HTML block
        ;; drop theirs anyway, any other block is given one.
        ending (cond
                 (and (< end edge) (== 10 (aget bytes end))) 1
                 (>= end edge) (if (or (= kind t-paragraph) (= kind t-html-block)) 0 nil)
                 :else nil)
        in-source (and ending
                       (zero? pad)
                       (or (zero? filled)
                           (and (< span-start edge) (joins b doc info tip span-end start))))]
    (if in-source
      (do (.set-span doc tip (if (zero? filled) start span-start) (+ end ending))
          (set-info info tip info-filled 1))
      (do (own b tip)
          (.room doc)
          (dotimes [_ pad] (.write-char doc 32))
          (.write-source doc start end)
          (.write-char doc 10)
          (.set-span-end doc tip (+ edge (.own-length doc)))))))

;; ---- Reading the lines -------------------------------------------------------

(defn- node
  "A node under `parent`, with what the pass keeps of it."
  [b parent kept start end]
  (let [^longs info (.info-array b)
        id (.node-count (.document b))]
    (when (> (* (inc id) info-size) (alength info))
      (set! (.info b) (Arrays/copyOf info (* info-size (max (* 2 (inc id)) (+ id 32))))))
    (let [^longs info (.info-array b)
          at (* id info-size)]
      (aset info (+ at info-open) 1)
      (aset info (+ at info-filled) 0)
      (aset info (+ at info-start-line) (.number b))
      (aset info (+ at info-end-line) (.number b))
      (aset info (+ at info-tag) data-none)
      (aset info (+ at info-a) 0)
      (aset info (+ at info-b) 0)
      (aset info (+ at info-c) 0))
    (.push (.document b) parent kept start end)))

(defn- add
  "A new block of `kept` kind under the innermost block that can hold it, now
  the tip."
  [b kept]
  (let [doc (.document b)
        kept-tag (bit-and 0xff kept)]
    (loop []
      (let [tip-kind (.tag doc (.tip b))
            holds (or (= tip-kind t-document)
                      (= tip-kind t-quote)
                      (= tip-kind t-item)
                      (= tip-kind t-footnote)
                      (and (= tip-kind t-list) (= kept-tag t-item)))]
        (if holds
          (set! (.tip b) (node b (.tip b) kept 0 0))
          (do (finalize b (.tip b) (dec (.number b)))
              (recur))))))
  (.tip b))

(defn- all-closed
  [b]
  (== (.old-tip b) (.last-matched b)))

(defn- close-unmatched
  [b]
  (let [doc (.document b)]
    (while (not= (.old-tip b) (.last-matched b))
      (let [parent (.parent doc (.old-tip b))]
        (finalize b (.old-tip b) (dec (.number b)))
        (set! (.old-tip b) parent)))))

(defn- fenced-lines
  "The lines of a fenced code block at the top of the document, taken without the
  work a line gets elsewhere: from `start`, every line up to one that may close
  the fence goes into the code as it is written, in one cut of the source. Where
  the next line starts."
  [b start]
  (let [tip (.tip b)
        ^longs info (.info-array b)
        doc (.document b)
        ^bytes bytes (.source b)
        len (alength bytes)]
    (if (or (not= (info-at info tip info-tag) data-fence)
            (not= 0 (info-at info tip info-c))
            (not= 0 (.parent doc tip))
            (and (= 1 (info-at info tip info-filled))
                 (not= (.span-end doc tip) start)))
      start
      (let [mark (info-at info tip info-a)
            [line taken]
            (loop [line start taken 0]
              (if (< line len)
                (let [spaces (loop [i line]
                               (if (and (< i (+ line 3)) (== 32 (aget bytes i)))
                                 (recur (inc i))
                                 i))
                      end (scan/line-end bytes line)]
                  ;; A line that ends in a carriage return, or the text's last, is read as any other.
                  (if (or (and (< spaces len) (== mark (aget bytes spaces)))
                          (< end 0)
                          (not= 10 (aget bytes end)))
                    [line taken]
                    (recur (inc end) (inc taken))))
                [line taken]))]
        (when (pos? taken)
          (let [from (if (= 1 (info-at info tip info-filled)) (.span-start doc tip) start)]
            (.set-span doc tip from line)
            (set-info info tip info-filled 1)
            (set! (.number b) (+ (.number b) taken))))
        line))))

(defn- angled
  "Whether the line that starts at `start` may close an HTML block: one of the
  first five kinds is open, or the line may open one."
  [b start]
  (let [^bytes bytes (.source b)
        ^longs info (.info-array b)
        kind (info-at info (.tip b) info-a)]
    (or (and (= data-html (info-at info (.tip b) info-tag)) (<= 1 kind 5))
        (loop [i start]
          (cond
            (or (>= i (min (+ start 4) (alength bytes))) (not= 32 (aget bytes i)))
            (== 60 (scan/byte-of bytes i))
            :else (recur (inc i)))))))

(defn- closes
  "Whether the line holds what closes an HTML block of `kind`, one of the first
  five."
  [b kind]
  (if (= angle-none (.angle b))
    false
    (let [^bytes bytes (.source b)
          start (min (.offset b) (.end b))
          end (.end b)
          from (if (= angle-at (.angle b)) (max 0 (- (.angle-at b) start)) 0)]
      (case kind
        1 (html-blocks/closes-verbatim bytes start end)
        2 (html-blocks/holds bytes start end from (.getBytes "-->"))
        3 (html-blocks/holds bytes start end from (.getBytes "?>"))
        4 (html-blocks/holds bytes start end from (.getBytes ">"))
        5 (html-blocks/holds bytes start end from (.getBytes "]]>"))
        false))))

(defn- ends?
  "Whether the line ends the block of `kind` open as the tip: one of the first
  five kinds of HTML block, a component (8) or a block of logic (9)."
  [b kind]
  (let [^bytes bytes (.source b)
        start (min (.offset b) (.end b))
        end (.end b)]
    (case (long kind)
      8 (and (not (wtags/in-fence (.scan b) bytes start end))
             (some? (wtags/line (.scan b) bytes start end)))
      9 (do (set! (.logic b) (+ (.logic b) (first (wtags/logic-line bytes start end))))
            (<= (.logic b) 0))
      (closes b kind))))

(defn- fence-indent
  "The fence's own indent is taken off each line of its code."
  [b indent]
  (let [^bytes bytes (.source b)
        end (.end b)]
    (loop [left indent]
      (when (and (pos? left) (== 32 (byte-at bytes end (.offset b))))
        (advance b 1 true)
        (recur (dec left))))
  :on))

(defn- fence-continues
  [b node-id mark len indent]
  (let [^bytes bytes (.source b)
        end (.end b)]
    (if (and (<= (.indent b) 3) (== mark (byte-at bytes end (.next b))))
      (let [run (scan/run-at bytes (.next b) mark)]
        (if (and (>= run len) (every? #(scan/is-space (aget bytes %)) (range (+ (.next b) run) end)))
          (do (finalize b node-id (.number b)) :closed)
          (fence-indent b indent)))
      (fence-indent b indent))))

(defn- continues
  "Whether a line goes on with a block that is open: `:on`, `:off`, or `:closed`
  when the line closed the block and is used up."
  [b node-id]
  (let [doc (.document b)
        ^longs info (.info-array b)
        ^bytes bytes (.source b)
        end (.end b)
        kind (.tag doc node-id)
        data (info-at info node-id info-tag)]
    (cond
      (= kind t-quote)
      (if (or (> (.indent b) 3) (not= 62 (byte-at bytes end (.next b))))
        :off
        (do (advance-next-nonspace b)
            (advance b 1 false)
            (when (scan/is-space (byte-at bytes end (.offset b)))
              (advance b 1 true))
            :on))

      (or (= kind t-paragraph) (= kind t-table))
      (if (= 1 (.blank b)) :off :on)

      (= kind t-list)
      :on

      (= data data-item)
      (cond
        (= 1 (.blank b))
        (if (= tree/none (.first doc node-id))
          :off
          (do (advance-next-nonspace b) :on))
        (>= (.indent b) (info-at info node-id info-a))
        (do (advance b (info-at info node-id info-a) true) :on)
        :else :off)

      (= data data-fence)
      (fence-continues b node-id (info-at info node-id info-a) (info-at info node-id info-b) (info-at info node-id info-c))

      (= data data-indented)
      (cond
        (>= (.indent b) 4) (do (advance b 4 true) :on)
        (= 1 (.blank b)) (do (advance-next-nonspace b) :on)
        :else :off)

      ;; The last two kinds of HTML block end at a blank line; a component goes on past one.
      (= data data-html)
      (if (and (= 1 (.blank b)) (<= 6 (info-at info node-id info-a) 7)) :off :on)

      (= data data-note)
      (cond
        (= 1 (.blank b)) (do (advance-next-nonspace b) :on)
        (>= (.indent b) 4) (do (advance b 4 true) :on)
        :else :off)

      :else :off)))

(defn- place
  "The rest of the line, put where it belongs."
  [b container]
  (let [doc (.document b)
        ^longs info (.info-array b)]
    (if (and (not (all-closed b)) (zero? (.blank b)) (= t-paragraph (.tag doc (.tip b))))
      ;; A lazy continuation line: text that goes on a paragraph inside containers
      ;; it did not mark.
      (add-line b)
      (do (close-unmatched b)
          (let [kind (.tag doc container)]
            (if (or (= kind t-code-block) (= kind t-html-block) (= kind t-paragraph))
              (let [opened (== (info-at info container info-start-line) (.number b))
                    data (info-at info container info-tag)]
                (when-not (and (= data data-fence) opened)
                  (add-line b)
                  ;; The first five kinds of HTML block end on the line that holds
                  ;; their close, a component on its closing tag, a block of logic
                  ;; on its `{/each}` or `{/if}`.
                  (when (and (= data data-html) (ends? b (info-at info container info-a)))
                    (finalize b container (.number b)))))
              (when (and (< (.offset b) (.end b)) (zero? (.blank b)))
                (if (= kind t-table)
                  (let [row (node b container (tree/kind :row 0) (.offset b) (.end b))]
                    (set-info info row info-open 0))
                  (do (add b (tree/kind :paragraph 0))
                      (advance-next-nonspace b)
                      (add-line b))))))))))

(defn- line
  [b line-start line-end]
  (set! (.old-tip b) (.tip b))
  (set! (.offset b) line-start)
  (set! (.end b) line-end)
  (set! (.column b) 0)
  (set! (.blank b) 0)
  (set! (.partial-tab b) 0)
  (set! (.number b) (inc (.number b)))
  (let [doc (.document b)
        ^longs info (.info-array b)
        ;; The open blocks this line goes on with, from the outermost in.
        [container stopped]
        (loop [container 0]
          (let [last (.last doc container)]
            (if (or (= last tree/none) (zero? (info-at info last info-open)))
              [container false]
              (do (find-next-nonspace b)
                  (let [go (continues b last)]
                    (cond
                      (= go :on) (recur last)
                      (= go :off) [(.parent doc last) false]
                      :else [0 true]))))))]
    (when-not stopped
      (set! (.last-matched b) container)
      ;; New blocks the rest of the line starts, until it is down to a leaf or to text.
      (let [kind (.tag doc container)]
        (loop [container container
               leaf (or (= kind t-code-block) (= kind t-html-block))]
          (if leaf
            (place b container)
            (do (find-next-nonspace b)
                (let [started (if (= 1 (.blank b)) :none (start b container))]
                  (case started
                    :none (do (advance-next-nonspace b) (place b container))
                    :container (recur (.tip b) false)
                    :leaf (recur (.tip b) true))))))))))

(defn- lines
  [b]
  (let [^bytes bytes (.source b)
        len (alength bytes)]
    (loop [start 0]
      (when (< start len)
        (if (angled b start)
          (let [[end first] (scan/unpack (scan/line-end-and bytes start 62))]
            (set! (.angle b) (if (< first 0) angle-none angle-at))
            (set! (.angle-at b) (max first 0))
            (line b start (if (< end 0) len end)))
          (do (set! (.angle b) angle-unknown)
              (line b start (let [end (scan/line-end bytes start)] (if (< end 0) len end)))))
        ;; A formula takes the lines up to its `\]` with its first.
        (let [end (.end b)
              crlf (and (<= (+ end 2) len) (== 13 (aget bytes end)) (== 10 (aget bytes (inc end))))
              start (min len (+ end 1 (if crlf 1 0)))]
          (recur (fenced-lines b start)))))
    (while (not= 0 (.tip b))
      (finalize b (.tip b) (.number b)))
    (finalize b 0 (.number b))))

;; ---- The blocks a line can start ---------------------------------------------

(defn- rest-is-blank
  [^bytes bytes from to]
  (every? #(scan/is-space (aget bytes %)) (range from to)))

(defn- last-index-of
  [^bytes text byte from]
  (loop [i from]
    (if (neg? i)
      nil
      (if (== byte (aget text i)) i (recur (dec i))))))

(defn- heading
  [b]
  (let [^bytes bytes (.source b)
        end (.end b)
        doc (.document b)
        level (scan/run-at bytes (.next b) 35)]
    (if (or (> level 6)
            (and (< (+ (.next b) level) end) (not (scan/is-space (aget bytes (+ (.next b) level))))))
      :none
      (do (advance-next-nonspace b)
          (advance b level false)
          (close-unmatched b)
          (let [node (add b (tree/kind :heading (min level 6)))
                ^longs info (.info-array b)
                [start end] (scan/unpack (scan/trimmed bytes (.offset b) (.end b)))
                ;; A closing run of `#`s is not part of the heading when a space comes before it.
                close (loop [close end]
                        (if (and (> close start) (== 35 (aget bytes (dec close))))
                          (recur (dec close))
                          close))
                end (if (= close start)
                      start
                      (if (and (< close end) (scan/is-space (aget bytes (dec close))))
                        (second (scan/unpack (scan/trimmed bytes start close)))
                        end))]
            (.set-span doc node start end)
            (set-info info node info-filled 1)
            (advance-to-end b)
            :leaf)))))

(defn- fence
  [b]
  (let [^bytes bytes (.source b)
        end (.end b)
        doc (.document b)
        mark (aget bytes (.next b))
        len (scan/run-at bytes (.next b) mark)
        ;; A formula's fence is two dollars or more; a backtick's or a dollar's has
        ;; none of its marks after it on its line, so `$$x$$` is a formula in a paragraph.
        least (if (== mark 36) 2 3)]
    (if (or (< len least)
            (and (not= mark 126) (>= (scan/find-until bytes (+ (.next b) len) end mark) 0)))
      :none
      (let [[start end] (scan/unpack (scan/trimmed bytes (+ (.next b) len) (.end b)))
            indent (.indent b)]
        (close-unmatched b)
        (let [node (add b (tree/kind :code-block 0))
              ^longs info (.info-array b)]
          (set-info info node info-tag data-fence)
          (set-info info node info-a mark)
          (set-info info node info-b len)
          (set-info info node info-c indent)
          (.set-extra doc node start end)
          (when (entity/escaped bytes start end)
            (.room doc)
            (let [from (+ (alength bytes) (.own-length doc))]
              (entity/unescape bytes start end (.own-buffer doc))
              (.set-extra doc node from (+ (alength bytes) (.own-length doc)))))
          (advance-to-end b)
          :leaf)))))

(defn- display
  "A formula in `\\[` and `\\]`: its lines are taken at once, and the pass goes on
  after them."
  [b]
  (let [^bytes bytes (.source b)
        doc (.document b)
        before (.offset b)
        line-start (loop [i (dec before)]
                     (cond
                       (neg? i) 0
                       (let [c (aget bytes i)] (or (== c 10) (== c 13))) (inc i)
                       :else (recur (dec i))))]
    (if-let [[tex stop] (formula/display bytes line-start before (.next b))]
      (do (close-unmatched b)
          (let [node (add b (tree/kind :math-block 0))]
            (.room doc)
            (let [from (+ (alength bytes) (.own-length doc))]
              (.write-string doc tex)
              (.set-span doc node from (+ (alength bytes) (.own-length doc))))
            (loop []
              (let [ending (scan/line-end bytes (.end b))]
                (when (and (>= ending 0) (< ending stop))
                  (let [crlf (and (<= (+ ending 2) (alength bytes))
                                  (== 13 (aget bytes ending)) (== 10 (aget bytes (inc ending))))]
                    (set! (.end b) (+ ending 1 (if crlf 1 0)))
                    (set! (.number b) (inc (.number b)))
                    (recur)))))
            (set! (.end b) (let [e (scan/line-end bytes stop)] (if (< e 0) (alength bytes) e)))
            (finalize b node (.number b))
            (advance-to-end b)
            :leaf))
      :none)))

(defn- widget-block
  "A component (8) or a block of logic (9), kept whole as a block of HTML is."
  [b kind]
  (close-unmatched b)
  (let [node (add b (tree/kind :html-block 0))
        ^longs info (.info-array b)]
    (set-info info node info-tag data-html)
    (set-info info node info-a kind)
    :leaf))

(defn- logic
  "`{#each …}` or `{#if …}` alone on its line opens a block of logic."
  [b]
  (if (some? (wtags/logic-open (.source b) (.next b) (.end b)))
    (do (set! (.logic b) 0)
        (widget-block b 9))
    :none))

(defn- html
  [b container]
  (let [^bytes bytes (.source b)
        doc (.document b)
        widgets (:widgets (.reads b))]
    (if-let [name (and widgets
                       (wtags/opener (Arrays/copyOfRange bytes (.next b) (.end b)) (:blocks widgets)))]
      (do (set! (.scan b) (wtags/scan-of name))
          (widget-block b 8))
      (let [inline (and widgets
                        (some? (wtags/opener (Arrays/copyOfRange bytes (.next b) (.end b)) (:inlines widgets))))
            kind (html-blocks/opens bytes (.next b) (.end b))]
        (if (nil? kind)
          :none
          ;; A lone tag does not interrupt a paragraph; an inline component starts one.
          (let [lazy (and (not (all-closed b)) (= t-paragraph (.tag doc (.tip b))))]
            (if (and (= 7 kind) (or (= t-paragraph (.tag doc container)) lazy inline))
              :none
              (do (close-unmatched b)
                  (let [node (add b (tree/kind :html-block 0))
                        ^longs info (.info-array b)]
                    (set-info info node info-tag data-html)
                    (set-info info node info-a kind)
                    :leaf)))))))))

(defn- setext
  "A line of `=` or `-` under a paragraph makes it a heading."
  [b container]
  (let [^bytes bytes (.source b)
        doc (.document b)
        rest-start (.next b)
        mark (aget bytes rest-start)
        run (scan/run-at bytes rest-start mark)]
    (if (or (not= t-paragraph (.tag doc container))
            (not (rest-is-blank bytes (+ rest-start run) (.end b))))
      :none
      (do (close-unmatched b)
          (if-not (definitions b container)
            :none
            (do (.set-kind doc container (tree/kind :heading (if (== mark 61) 1 2)))
                (advance-to-end b)
                :leaf))))))

(defn- rule
  [b]
  (let [^bytes bytes (.source b)
        from (.next b)
        end (.end b)
        mark (aget bytes from)
        ;; Most lines that open so are an item's text or a word in bold: the first
        ;; byte that is neither the mark nor a space says it.
        other (loop [i from]
                (cond
                  (>= i end) false
                  (let [c (aget bytes i)] (and (not= c mark) (not (scan/is-space c)))) true
                  :else (recur (inc i))))
        marks (loop [i from n 0]
                (if (< i end)
                  (recur (inc i) (if (== mark (aget bytes i)) (inc n) n))
                  n))]
    (if (or other (< marks 3))
      :none
      (do (close-unmatched b)
          (add b (tree/kind :rule 0))
          (advance-to-end b)
          :leaf))))

(defn- start
  "The blocks the line can start, tried in the order CommonMark gives them."
  [b container]
  (let [^bytes bytes (.source b)
        doc (.document b)
        end (.end b)
        reads (.reads b)
        widgets (:widgets reads)
        next (.next b)
        first (byte-at bytes end next)
        paragraph (= t-paragraph (.tag doc container))]
    (if (>= (.indent b) 4)
      (if (= t-paragraph (.tag doc (.tip b)))
        :none
        (do (advance b 4 true)
            (close-unmatched b)
            (let [node (add b (tree/kind :code-block 0))
                  ^longs info (.info-array b)]
              (set-info info node info-tag data-indented))
            :leaf))
      (case first
        62 (do (advance-next-nonspace b)
               (advance b 1 false)
               (when (scan/is-space (byte-at bytes end (.offset b)))
                 (advance b 1 true))
               (close-unmatched b)
               (add b (tree/kind :quote 0))
               :container)
        35 (heading b)
        (96 126) (fence b)
        36 (if (:math reads) (fence b) :none)
        92 (if (and (:math reads) (== 91 (byte-at bytes end (inc next))))
             (display b)
             :none)
        91 (if (:gfm reads) (footnote b) :none)
        60 (html b container)
        123 (if widgets (logic b) :none)
        61 (if paragraph (setext b container) :none)
        45 (let [tried (table b container)]
             (if (= :none tried)
               (let [tried (setext b container)]
                 (if (= :none tried)
                   (let [tried (rule b)]
                     (if (= :none tried) (item b container) tried))
                   tried))
               tried))
        42 (let [tried (rule b)]
             (if (= :none tried) (item b container) tried))
        95 (rule b)
        (43 48 49 50 51 52 53 54 55 56 57) (item b container)
        (124 58) (table b container)
        :none))))

(defn- item
  "A list item's marker: a bullet, or a number and its delimiter."
  [b container]
  (let [^bytes bytes (.source b)
        doc (.document b)
        end (.end b)
        rest-start (.next b)
        first (aget bytes rest-start)
        [len bullet delimiter number]
        (if (or (== first 42) (== first 43) (== first 45))
          [1 first 0 0]
          (let [digits (loop [i rest-start]
                         (if (and (< i end) (scan/is-ascii-digit (aget bytes i)))
                           (recur (inc i))
                           i))
                n (- digits rest-start)
                delimiter (byte-at bytes end digits)]
            (if (or (zero? n) (> n 9) (not (or (== delimiter 46) (== delimiter 41))))
              nil
              [(inc n) 0 delimiter (loop [i rest-start number 0]
                                     (if (< i digits)
                                       (recur (inc i) (+ (* number 10) (- (aget bytes i) 48)))
                                       number))])))]
    (if (or (nil? len)
            (and (< (+ rest-start len) end)
                 (not (scan/is-space (aget bytes (+ rest-start len))))))
      :none
      ;; Only a bullet with text, or a list that starts at 1, interrupts a paragraph.
      (let [empty (rest-is-blank bytes (+ rest-start len) end)]
        (if (and (= t-paragraph (.tag doc container))
                 (or empty (and (not= 0 delimiter) (not= 1 number))))
          :none
          (let [marker-offset (.indent b)]
            (advance-next-nonspace b)
            (advance b len true)
            (let [column (.column b)
                  offset (.offset b)]
              (while (and (< (- (.column b) column) 5) (scan/is-space (byte-at bytes end (.offset b))))
                (advance b 1 true))
              (let [spaces (- (.column b) column)
                    padding (if (and (<= 1 spaces 4) (< (.offset b) end))
                              (+ len spaces)
                              ;; An item that starts with indented code, or with nothing: one
                              ;; space is its indent.
                              (do (set! (.column b) column)
                                  (set! (.offset b) offset)
                                  (set! (.partial_tab b) 0)
                                  (when (scan/is-space (byte-at bytes end (.offset b)))
                                    (advance b 1 true))
                                  (inc len)))]
                (close-unmatched b)
                (let [^longs info (.info-array b)
                      same (and (= data-list (info-at info (.tip b) info-tag))
                                (== bullet (info-at info (.tip b) info-a))
                                (== delimiter (info-at info (.tip b) info-b)))]
                  (when-not same
                    (let [list (add b (tree/kind :list (bit-or (if (not= 0 delimiter) 1 0) 2)))
                          ^longs info (.info-array b)]
                      (set-info info list info-tag data-list)
                      (set-info info list info-a bullet)
                      (set-info info list info-b delimiter)
                      (.set-num doc list number)))
                (let [item (add b (tree/kind :item 0))
                      ^longs info (.info-array b)]
                  (set-info info item info-tag data-item)
                  (set-info info item info-a (+ marker-offset padding)))
                :container)))))))))

(defn- table
  "A delimiter row under a paragraph's last line, with as many cells as that
  line, makes the line a table's header."
  [b container]
  (let [^bytes bytes (.source b)
        doc (.document b)
        rest-start (.next b)
        end (.end b)]
    (if (or (not (:gfm (.reads b))) (not= t-paragraph (.tag doc container)))
      :none
      (let [shaped (every? (fn [i]
                             (let [c (aget bytes i)]
                               (or (== c 45) (== c 58) (== c 124) (scan/is-space c))))
                           (range rest-start end))
            ;; A list item that can interrupt the paragraph is one before it is a row of
            ;; dashes: GitHub's parser tries a table after every block of CommonMark's.
            item (and (== 45 (aget bytes rest-start))
                      (< (inc rest-start) end)
                      (scan/is-space (aget bytes (inc rest-start)))
                      (not (rest-is-blank bytes (+ rest-start 2) end)))
            piped (>= (scan/find-until bytes rest-start end 124) 0)]
        (if (or (not shaped) item (not piped))
          :none
          (let [first (count (.aligns-vector doc))
                valid (volatile! true)
                _ (doseq [[cell-start cell-end] (table/cells bytes rest-start end)]
                    (if-let [align (table/align bytes cell-start cell-end)]
                      (.push-align doc align)
                      (vreset! valid false)))
                columns (- (count (.aligns-vector doc)) first)
                span-start (.span-start doc container)
                span-end (.span-end doc container)
                ^bytes text (.getBytes ^String (.text doc span-start span-end))
                body-len (if (and (pos? (alength text)) (== 10 (aget text (dec (alength text)))))
                           (dec (alength text))
                           (alength text))
                line (inc (or (last-index-of text 10 (dec body-len)) -1))
                headers (count (table/cells text line body-len))
                [h-start h-end] (scan/unpack (scan/trimmed text line body-len))
                ;; A header that is a pipe alone has no cell to head a column with.
                lone (and (= 1 (- h-end h-start)) (== 124 (aget text h-start)))]
            (if (or (not @valid) lone (not= headers columns))
              (do (.truncate-aligns doc first) :none)
              (do (close-unmatched b)
                  (let [header-start (+ span-start line)
                        table-id (if (zero? line)
                                   (do (.set-kind doc container (tree/kind :table 0)) container)
                                   ;; The lines above the header stay a paragraph.
                                   (do (.set-span-end doc container header-start)
                                       (finalize b container (max 0 (- (.number b) 2)))
                                       (let [table-id (add b (tree/kind :table 0))
                                             ^longs info (.info-array b)]
                                         (set-info info table-id info-start-line (dec (.number b)))
                                         table-id)))
                        ^longs info (.info-array b)]
                    (.set-num doc table-id first)
                    (.set-extra doc table-id columns 0)
                    (.set-span doc table-id 0 0)
                    (let [row (node b table-id (tree/kind :row 1) header-start (+ span-start body-len))]
                      (set-info info row info-open 0))
                    (advance-to-end b)
                    :leaf)))))))))

(defn- footnote
  [b]
  (let [^bytes bytes (.source b)
        end (.end b)
        next (.next b)]
    (if (not= 94 (byte-at bytes end (inc next)))
      :none
      (let [start (+ next 2)
            stop (notes/stop bytes start end)
            name (notes/label bytes start stop)]
        (if (or (nil? name) (not= 58 (byte-at bytes end (inc stop))))
          :none
          (do (advance-next-nonspace b)
              (advance b (- (+ stop 2) (.next b)) false)
              ;; The spaces after the colon are the marker's: what follows is the
              ;; definition's text.
              (while (scan/is-space (byte-at bytes end (.offset b)))
                (advance b 1 true))
              (close-unmatched b)
              (let [node (add b (tree/kind :footnote 0))
                    ^longs info (.info-array b)]
                (set-info info node info-tag data-note)
                (notes/define! (.footnotes b) name node)
                :container)))))))

;; ---- A block closed ----------------------------------------------------------

(defn- finalize
  [b node-id line-number]
  (let [doc (.document b)
        ^longs info (.info-array b)
        above (.parent doc node-id)
        kind (.tag doc node-id)
        last (.last doc node-id)
        data (info-at info node-id info-tag)]
    (set-info info node-id info-open 0)
    (set-info info node-id info-end-line line-number)
    (cond
      (= kind t-paragraph)
      ;; A paragraph that was only definitions draws nothing, but in a list item it
      ;; was a block: it stays until the list is judged loose or tight (CommonMark's
      ;; example 317).
      (let [in-item (and (not= above tree/none) (= t-item (.tag doc above)))]
        (when (and (not (definitions b node-id)) (not in-item))
          (.unlink doc node-id)))

      (= data data-indented)
      (trim-code b node-id line-number)

      (and (= data data-html) (<= 8 (info-at info node-id info-a) 9))
      (.set-kind doc node-id (if (= 8 (info-at info node-id info-a))
                               (tree/kind :component 0)
                               (tree/kind :logic 0)))

      (= data data-fence)
      (formula-block b node-id (info-at info node-id info-a))

      (= kind t-list)
      (let [payload (tree/payload-of (.kind doc node-id))
            tight (tight b node-id)]
        (.set-kind doc node-id (tree/kind :list (bit-or (bit-and 1 payload) (if tight 2 0))))
        (unlink-emptied b node-id)
        (when (not= last tree/none)
          (set-info info node-id info-end-line (info-at info last info-end-line))))

      (= kind t-item)
      (set-info info node-id info-end-line
                (if (= last tree/none)
                  (info-at info node-id info-start-line)
                  (info-at info last info-end-line))))
    (set! (.tip b) (if (= above tree/none) 0 above))))

(defn- text-bytes
  "The text of `span` as bytes, whether the source holds it or the own text does."
  [b doc start end]
  (let [^bytes bytes (.source b)
        edge (alength bytes)]
    (if (< start edge)
      (Arrays/copyOfRange bytes start (min end edge))
      (.slice (.own-buffer doc) (- start edge) (- end edge)))))

(defn- definitions
  "The definitions a paragraph starts with, taken out of it: whether any text is
  left."
  [b node-id]
  (let [doc (.document b)
        ^bytes bytes (.source b)
        ^longs info (.info-array b)]
    (loop []
      (let [start (.span-start doc node-id)
            text (.text doc start (.span-end doc node-id))]
        (if-not (.startsWith ^String text "[")
          (let [left (not (every? #(scan/is-blank (int %)) text))]
            (when-not left
              (set-info info node-id info-filled 0))
            left)
          (if-not (.contains ^String text "]:")
            true
            (if-let [taken (refs/define! (.definitions b) (.getBytes text) (.own-buffer doc) (alength bytes))]
              (do (.set-span-start doc node-id (+ start taken))
                  (recur))
              true)))))))

(defn- formula-block
  "A fence of dollars, or one whose language is `math`, is a formula where
  formulas are read: its text the LaTeX, with no line ending after it."
  [b node-id mark]
  (when (:math (.reads b))
    (let [doc (.document b)
          start (.span-start doc node-id)
          end (.span-end doc node-id)
          info-text (.text doc (.extra-start doc node-id) (.extra-end doc node-id))
          math (or (== mark 36)
                   (= "math" (first (str/split info-text #"\s+"))))]
      (when math
        (.set-kind doc node-id (tree/kind :math-block 0))
        (let [text (.text doc start end)]
          (.set-span-end doc node-id (- end (if (.endsWith ^String text "\n") 1 0))))))))

(defn- trim-code
  "An indented code block ends at its last line that is not blank, in its lines
  as in its text: a list judged by the blank lines between its blocks must see
  the ones after it."
  [b node-id line-number]
  (let [doc (.document b)
        ^longs info (.info-array b)
        start (.span-start doc node-id)
        ^bytes text (text-bytes b doc start (.span-end doc node-id))
        [cut blank]
        (loop [end (alength text) blank 0]
          (if (pos? end)
            (let [line-start (inc (or (last-index-of text 10 (- end 2)) -1))]
              (if (some #(not (scan/is-blank (aget text %))) (range line-start end))
                [end blank]
                (recur line-start (inc blank))))
            [end blank]))]
    (.set-span-end doc node-id (+ start cut))
    (set-info info node-id info-end-line
              (max (info-at info node-id info-start-line) (max 0 (- line-number blank))))))

(defn- unlink-emptied
  "The paragraphs of `list`'s items that were only definitions, taken out once
  it is judged."
  [b list-id]
  (let [doc (.document b)
        ^longs info (.info-array b)]
    (loop [item (.first doc list-id)]
      (when (not= item tree/none)
        (loop [block (.first doc item)]
          (when (not= block tree/none)
            (let [next (.next doc block)]
              (when (and (= t-paragraph (.tag doc block)) (zero? (info-at info block info-filled)))
                (.unlink doc block))
              (recur next))))
        (recur (.next doc item))))))

(defn- parted
  "Whether a blank line parts `first` from the sibling after it."
  [b first]
  (let [doc (.document b)
        ^longs info (.info-array b)
        next (.next doc first)]
    (and (not= next tree/none)
         (not= (inc (info-at info first info-end-line)) (info-at info next info-start-line)))))

(defn- tight
  "A list is tight when no blank line parts its items, nor the blocks of any of
  them."
  [b list-id]
  (let [doc (.document b)]
    (loop [item (.first doc list-id)]
      (if (= item tree/none)
        true
        (if (parted b item)
          false
          (let [loose (loop [block (.first doc item)]
                        (cond
                          (= block tree/none) false
                          (parted b block) true
                          :else (recur (.next doc block))))]
            (if loose false (recur (.next doc item)))))))))

;; ---- The pass ----------------------------------------------------------------

(defn read
  "The document `doc` (empty but for its root) read into blocks as `reads` has
  it, their inlines unread. The definitions its links may name and its
  footnotes are kept in the atoms the pass holds."
  [doc reads]
  (let [info (long-array (* info-size (max 64 (.capacity doc))))
        b (Blocks. (.source-bytes doc) doc info (refs/refs) (notes/notes) reads (wtags/scan-of "")
                   0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
    (aset info info-open 1)
    (aset info info-start-line 1)
    (aset info info-end-line 1)
    (lines b)
    b))
