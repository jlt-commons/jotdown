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
            [jotdown.widgets.tags :as wtags]
            [jolt.native :refer [native defnative]])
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
(def ^:private k-document (tree/kind :document 0))
(def ^:private k-paragraph (tree/kind :paragraph 0))
(def ^:private k-heading (tree/kind :heading 0))
(def ^:private k-rule (tree/kind :rule 0))
(def ^:private k-quote (tree/kind :quote 0))
(def ^:private k-list (tree/kind :list 0))
(def ^:private k-item (tree/kind :item 0))
(def ^:private k-code-block (tree/kind :code-block 0))
(def ^:private k-html-block (tree/kind :html-block 0))
(def ^:private k-table (tree/kind :table 0))
(def ^:private k-row (tree/kind :row 0))
(def ^:private k-row-head (tree/kind :row 1))
(def ^:private k-footnote (tree/kind :footnote 0))
(def ^:private k-math-block (tree/kind :math-block 0))
(def ^:private k-component (tree/kind :component 0))
(def ^:private k-logic (tree/kind :logic 0))

(declare finalize start definitions tight item table footnote
         trim-code formula-block unlink-emptied parted text-bytes
         continues place own joins add-line byte-at rest-is-blank add ends?
         heading fence footnote html logic-line setext rule table display fence-continues)

(defn scan-spaces "Past the spaces and tabs from `from` to `end`, a tab advancing to the next
  multiple from four of `column`: the place and column, packed next low, column
  high."
  ^long [^bytes bytes ^long from ^long end ^long column]
  (native ^:hold-gc [^bytes bytes ^long from ^long end ^long column]
    (loop [at from col column]
      (if (< at end)
        (let [c (aget bytes at)]
          (if (== c 32)
            (recur (inc at) (inc col))
            (if (== c 9)
              (recur (inc at) (+ col (- 4 (rem col 4))))
              (bit-or at (bit-shift-left col 32)))))
        (bit-or at (bit-shift-left col 32))))))

(defn- fence-lines-scan
  "Where the next line starting with `mark` (or ending without a line feed) is
  from `start`, and how many lines came before it, packed line low, count high."
  ^long [^bytes bs ^long start ^long mark]
  (native ^:hold-gc [^bytes bs ^long start ^long mark]
    (let [len (alength bs)]
      (loop [ln start taken 0]
        (if (< ln len)
          (let [lim (min len (+ ln 3))
                spaces (loop [i ln]
                         (if (and (< i lim) (== 32 (aget bs i)))
                           (recur (inc i))
                           i))
                lend (loop [j ln]
                       (if (< j len)
                         (let [c (aget bs j)]
                           (if (or (== c 10) (== c 13))
                             j
                             (recur (inc j))))
                         -1))]
            (if (or (and (< spaces len) (== mark (aget bs spaces)))
                    (< lend 0)
                    (not= 10 (aget bs lend)))
              (+ ln (* taken 4294967296))
              (recur (inc lend) (inc taken))))
          (+ ln (* taken 4294967296)))))))

(defn- next-line
  "The end of the line that starts at `start` and the start of the line after
  it, packed end low, next high; `start` is past the text when there is none."
  ^long [^bytes bs ^long start ^long len]
  (native ^:hold-gc [^bytes bs ^long start ^long len]
    (let [e (loop [i start]
              (if (< i len)
                (let [c (aget bs i)]
                  (if (or (== c 10) (== c 13))
                    i
                    (recur (inc i))))
                -1))]
      (if (< e 0)
        (+ len (* len 4294967296))
        (let [crlf (and (<= (+ e 2) len)
                        (== 13 (aget bs e))
                        (== 10 (aget bs (inc e))))
              nxt (min len (+ e 1 (if crlf 1 0)))]
          (+ e (* nxt 4294967296)))))))

(def ^:private html-comment-end (.getBytes "-->"))
(def ^:private html-pi-end (.getBytes "?>"))
(def ^:private html-decl-end (.getBytes ">"))
(def ^:private html-cdata-end (.getBytes "]]>"))

(defn- last-index-of
  [^bytes text ^long byte ^long from]
  (loop [i from]
    (if (neg? i)
      nil
      (if (== byte (aget text i)) i (recur (dec i))))))
;; The pass's state.
(deftype Blocks [^bytes source ^jotdown.tree.Document doc ^:unsynchronized-mutable ^longs info
                 defs-atom notes-atom ^long flags widgets
                 ^:unsynchronized-mutable ^jotdown.widgets.tags.Scan scan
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
  (widgets-list [this] widgets)
  (scanner [this] scan)
  (node [this ^long parent ^long kept ^long span]
    (let [^jotdown.tree.Document d doc
          ^long id (.node-count d)
          ^longs inf0 info
          ^longs inf (if (> (* (inc id) 8) (alength inf0))
                       (let [^longs grown (Arrays/copyOf inf0 (* 8 (max (* 2 (inc id)) (+ id 32))))]
                         (set! info grown)
                         grown)
                       inf0)
          ^long at (* id 8)
          ^long line-number number]
      (aset inf at 1)
      (aset inf (+ at 1) 0)
      (aset inf (+ at 2) line-number)
      (aset inf (+ at 3) line-number)
      (aset inf (+ at 4) 0)
      (aset inf (+ at 5) 0)
      (aset inf (+ at 6) 0)
      (aset inf (+ at 7) 0)
      (.push d parent kept span)
      id))
  (find-next-nonspace [this ^bytes bytes]
    (let [^long end0 end
          ^long offset0 offset
          ^long column0 column]
      (if (or (>= offset0 end0)
              (let [c (aget bytes offset0)]
                (and (not= c 32) (not= c 9))))
        (do (set! blank (if (>= offset0 end0) 1 0))
            (set! next offset0)
            (set! next-column column0)
            (set! indent 0))
        (let [^long r (scan-spaces bytes offset0 end0 column0)
              ^long next0 (rem r 4294967296)
              ^long column1 (quot r 4294967296)]
          (set! blank (if (>= next0 end0) 1 0))
          (set! next next0)
          (set! next-column column1)
          (set! indent (- column1 column0)))))
    nil)
  (advance-next [this]
    (set! offset next)
    (set! column next-column)
    (set! partial-tab 0)
    nil)
  (advance [this ^long count columns]
    (let [^bytes bs source
          ^long lim end]
      (if columns
        (loop [^long left count ^long at offset ^long col column ^long partial 0]
          (if (and (pos? left) (< at lim))
            (if (== 9 (aget bs at))
              (let [^long to-tab (- 4 (rem col 4))
                    partial? (> to-tab left)
                    ^long step (min to-tab left)]
                (recur (- left step)
                       (if partial? at (inc at))
                       (+ col step)
                       (if partial? 1 0)))
              (recur (dec left) (inc at) (inc col) 0))
            (do (set! offset at)
                (set! column col)
                (set! partial-tab partial)
                nil)))
        (loop [^long left count ^long at offset ^long col column]
          (if (and (pos? left) (< at lim))
            (if (== 9 (aget bs at))
              (recur (dec left) (inc at) (+ col (- 4 (rem col 4))))
              (recur (dec left) (inc at) (inc col)))
            (do (set! offset at)
                (set! column col)
                (set! partial-tab 0)
                nil))))
      nil))
  (fenced-lines [this ^long start]
    (let [^long tip0 tip
          ^longs inf info
          ^jotdown.tree.Document d doc
          ^bytes bs source
          ^long len (alength bs)]
      (if (or (not= (aget inf (+ (* tip0 8) info-tag)) data-fence)
              (not= 0 (aget inf (+ (* tip0 8) info-c)))
              (not= 0 (.parent d tip0))
              (and (= 1 (aget inf (+ (* tip0 8) info-filled)))
                   (not= (.span-end d tip0) start)))
        start
        (let [^long mark (aget inf (+ (* tip0 8) info-a))
              ^long packed (fence-lines-scan bs start mark)
              ^long line0 (rem packed 4294967296)
              ^long taken (quot packed 4294967296)]
          (when (pos? taken)
            (let [^long from (if (= 1 (aget inf (+ (* tip0 8) info-filled))) (.span-start d tip0) start)]
              (.set-span d tip0 from line0)
              (aset inf (+ (* tip0 8) info-filled) 1)
              (set! number (+ number taken))))
          line0))))
  (angled [this ^long start]
    (let [^longs inf info
          ^long tip0 tip
          ^long kind (aget inf (+ (* tip0 8) info-a))
          ^bytes bs source
          ^long len (alength bs)
          ^long limit (min (+ start 4) len)]
      (or (and (= data-html (aget inf (+ (* tip0 8) info-tag))) (<= 1 kind 5))
          (loop [^long i start]
            (if (< i limit)
              (if (== 32 (aget bs i))
                (recur (inc i))
                (== 60 (aget bs i)))
              false)))))
  (close-unmatched [this]
    (let [^jotdown.tree.Document d doc
          ^longs ns (.nodes-array d)
          ^long old0 old-tip
          ^long matched last-matched]
      (loop [^long old old0]
        (when (not= old matched)
          (let [^long parent (aget ns (+ (* old 11) 6))]
            (.finalize this old (dec number))
            (set! old-tip parent)
            (recur parent))))))
  (add-line [this]
    (let [^jotdown.tree.Document d doc
          ^bytes bs source
          ^longs inf info
          ^long tip0 tip
          ^long edge (alength bs)
          ^long pad (if (= 1 partial-tab)
                      (do (set! offset (inc offset))
                          (- 4 (rem column 4)))
                      0)
          ^long start0 (min offset end)
          ^long end0 end
          ^longs ns0 (.nodes-array d)
          ^long span-start (aget ns0 (+ (* tip0 11) 1))
          ^long span-end (aget ns0 (+ (* tip0 11) 2))
          ^long filled0 (aget inf (+ (* tip0 8) info-filled))
          ^long kind0 (bit-and (aget ns0 (* tip0 11)) 0xff)
          ^long ending (cond
                         (and (< end0 edge) (== 10 (aget bs end0))) 1
                         (>= end0 edge) (if (or (= kind0 t-paragraph) (= kind0 t-html-block)) 0 -1)
                         :else -1)
          in-source (and (>= ending 0)
                         (zero? pad)
                         (or (zero? filled0)
                             (and (< span-start edge)
                                  (.joins this tip0 span-end start0))))]
      (if in-source
        (let [^longs ns ns0
              ^long at (* tip0 11)]
          (aset ns (+ at 1) (if (zero? filled0) start0 span-start))
          (aset ns (+ at 2) (+ end0 ending))
          (aset inf (+ (* tip0 8) info-filled) 1))
        (do (.own this tip0)
            (dotimes [_ pad] (.write-char d 32))
            (.write-source d start0 end0)
            (.write-char d 10)
            (let [^longs ns (.nodes-array d)]
              (aset ns (+ (* tip0 11) 2) (+ edge (.own-length d)))))))
    nil)
  (finalize [this ^long node-id ^long line-number]
    (let [^jotdown.tree.Document d doc
          ^longs inf info
          ^longs ns (.nodes-array d)
          ^long at (* node-id 11)
          ^long above (aget ns (+ at 6))
          ^long kind (bit-and (aget ns at) 0xff)
          ^long last0 (aget ns (+ at 10))
          ^long data (aget inf (+ (* node-id 8) info-tag))]
      (aset inf (* node-id 8) 0)
      (aset inf (+ (* node-id 8) info-end-line) line-number)
      (cond
        (= kind t-paragraph)
        (let [in-item (and (not= above tree/none)
                           (= t-item (bit-and (aget ns (* above 11)) 0xff)))
              ^long start0 (aget ns (+ at 1))
              ^long end0 (aget ns (+ at 2))
              ^bytes bs source
              ^long edge (alength bs)
              plain (and (< start0 end0)
                         (let [^long c (if (< start0 edge)
                                         (aget bs start0)
                                         (.byte-at ^jotdown.tree.Buffer (.own-buffer d) (- start0 edge)))]
                           (and (not= c 91)
                                (not (or (== c 32) (== c 9) (== c 10)
                                         (== c 13) (== c 11) (== c 12))))))]
          (when (and (not plain)
                     (not (.take-defs this node-id start0 end0))
                     (not in-item))
            (.unlink d node-id)))

        (= data data-indented)
        (.trim-code this node-id line-number)

        (and (= data data-html) (<= 8 (aget inf (+ (* node-id 8) info-a)) 9))
        (aset ns at (if (= 8 (aget inf (+ (* node-id 8) info-a))) k-component k-logic))

        (= data data-fence)
        (.formula-block this node-id (aget inf (+ (* node-id 8) info-a)))

        (= kind t-list)
        (let [^long payload (quot (aget ns at) 256)
              tight? (.tight this node-id)]
          (aset ns at (+ t-list (* (bit-or (bit-and 1 payload) (if tight? 2 0)) 256)))
          (.unlink-emptied this node-id)
          (when (not= last0 tree/none)
            (aset inf (+ (* node-id 8) info-end-line)
                  (aget inf (+ (* last0 8) info-end-line)))))

        (= kind t-item)
        (aset inf (+ (* node-id 8) info-end-line)
              (if (= last0 tree/none)
                (aget inf (+ (* node-id 8) info-start-line))
                (aget inf (+ (* last0 8) info-end-line)))))
      (set! tip (if (= above tree/none) 0 above))
      nil))
  (lines [this]
    (let [^bytes bs source
          ^jotdown.tree.Document d doc
          ^long len (alength bs)]
      (loop [^long start 0]
        (when (< start len)
          (let [^longs inf info
                ^long tip0 tip
                ^long kind (aget inf (+ (* tip0 8) info-a))
                ^long limit (min (+ start 4) len)
                angled? (or (and (= data-html (aget inf (+ (* tip0 8) info-tag))) (<= 1 kind 5))
                            (loop [^long i start]
                              (if (< i limit)
                                (if (== 32 (aget bs i))
                                  (recur (inc i))
                                  (== 60 (aget bs i)))
                                false)))]
            (let [^long start1
                  (if angled?
                    (let [^long r (scan/line-end-and bs start 62)
                          ^long end0 (dec (rem r 4294967296))
                          ^long first (dec (quot r 4294967296))]
                      (set! angle (if (< first 0) angle-none angle-at))
                      (set! angle-at (max first 0))
                      (.line-end this start (if (< end0 0) len end0))
                      (let [^long cur end
                            crlf (and (<= (+ cur 2) len)
                                      (== 13 (aget bs cur)) (== 10 (aget bs (inc cur))))]
                        (min len (+ cur 1 (if crlf 1 0)))))
                    (let [^long packed (next-line bs start len)
                          ^long end0 (rem packed 4294967296)
                          ^long nxt (quot packed 4294967296)]
                      (set! angle angle-unknown)
                      (.line-end this start end0)
                      (if (== (long end) end0)
                        nxt
                        (let [^long cur end
                              crlf (and (<= (+ cur 2) len)
                                        (== 13 (aget bs cur)) (== 10 (aget bs (inc cur))))]
                          (min len (+ cur 1 (if crlf 1 0)))))))
                  ^longs inf2 info
                  ^long tip1 tip]
              (if (and (= data-fence (aget inf2 (+ (* tip1 8) info-tag)))
                       (zero? (aget inf2 (+ (* tip1 8) info-c)))
                       (zero? (.parent d tip1))
                       (or (zero? (aget inf2 (+ (* tip1 8) info-filled)))
                           (= (.span-end d tip1) start1)))
                (recur (.fenced-lines this start1))
                (recur start1))))))
      (while (not= 0 tip)
        (.finalize this tip number))
      (.finalize this 0 number))
    nil)
  (add [this ^long kept]
    (let [^jotdown.tree.Document d doc
          ^long kept-tag (bit-and 0xff kept)]
      (loop []
        (let [^longs ns (.nodes-array d)
              ^long tip0 tip
              ^long tip-kind (bit-and (aget ns (* tip0 11)) 0xff)
              holds (or (= tip-kind t-document)
                        (= tip-kind t-quote)
                        (= tip-kind t-item)
                        (= tip-kind t-footnote)
                        (and (= tip-kind t-list) (= kept-tag t-item)))]
          (if holds
            (set! tip (.node this tip0 kept 0))
            (do (.finalize this tip0 (dec number))
                (recur)))))
      tip))
  (place [this ^long container]
    (let [^jotdown.tree.Document d doc
          ^bytes bs source
          ^longs inf0 info
          ^longs ns (.nodes-array d)
          ^long tip0 tip
          ^long old0 old-tip
          ^long matched last-matched
          ^long container0 container]
      (if (and (not= old0 matched) (== 0 blank)
               (= t-paragraph (bit-and (aget ns (* tip0 11)) 0xff)))
        (.add-line this)
        (do (.close-unmatched this)
            (let [^long kind (bit-and (aget ns (* container0 11)) 0xff)]
              (if (or (= kind t-code-block) (= kind t-html-block) (= kind t-paragraph))
                (let [^long c8 (* container0 8)
                      opened (== (aget inf0 (+ c8 info-start-line)) (long number))
                      ^long data (aget inf0 (+ c8 info-tag))]
                  (when-not (and (= data data-fence) opened)
                    (.add-line this)
                    (when (and (= data data-html)
                               (.ends? this (aget inf0 (+ c8 info-a))))
                      (.finalize this container0 number))))
                (when (and (< offset end) (== 0 blank))
                  (if (= kind t-table)
                    (let [^long row (.node this container0 k-row (+ offset (* (long end) 4294967296)))]
                      (aset ^longs (.info-array this) (+ (* row 8) info-open) 0))
                    (do (.add this k-paragraph)
                        (.advance-next this)
                        (.add-line this))))))))
      nil))
  (item [this ^long container]
    (let [^bytes bytes source
          ^long end0 end
          ^long rs next
          ^long first0 (aget bytes rs)
          bullet? (or (== first0 42) (== first0 43) (== first0 45))
          ^long digits (if bullet? rs
                          (loop [^long i rs]
                            (if (and (< i end0)
                                     (let [c (aget bytes i)]
                                       (and (<= 48 c 57))))
                              (recur (inc i))
                              i)))
          ^long n (if bullet? 1 (- digits rs))
          ^long delimiter (if bullet? 0 (if (< digits end0) (aget bytes digits) 0))
          valid? (or bullet?
                     (and (pos? n) (<= n 9)
                          (or (== delimiter 46) (== delimiter 41))))
          ^long len (if bullet? 1 (inc n))
          ^long bullet (if bullet? first0 0)
          ^long list-number (if bullet?
                              0
                              (loop [^long i rs ^long num 0]
                                (if (< i digits)
                                  (recur (inc i) (+ (* num 10) (- (aget bytes i) 48)))
                                  num)))]
      (if (or (not valid?)
              (and (< (+ rs len) end0)
                   (not (scan/is-space (aget bytes (+ rs len))))))
        :none
        (let [empty (scan/all-space? bytes (+ rs len) end0)]
          (if (and (= t-paragraph (bit-and (aget (.nodes-array doc) (* container 11)) 0xff))
                   (or empty (and (not= 0 delimiter) (not= 1 list-number))))
            :none
            (let [^long marker-offset indent]
              (set! offset (long next))
              (set! column (long next-column))
              (set! partial-tab 0)
              (.advance this len true)
              (let [^long column0 column
                    ^long offset0 offset]
                (while (and (< (- column column0) 5)
                            (let [c (if (< (long offset) end0) (aget bytes (long offset)) 0)]
                              (or (== c 32) (== c 9))))
                  (.advance this 1 true))
                (let [^long spaces (- column column0)
                      ^long padding (if (and (<= 1 spaces 4) (< offset end0))
                                      (+ len spaces)
                                      (do (set! column column0)
                                          (set! offset offset0)
                                          (set! partial-tab 0)
                                          (when (let [c (if (< (long offset) end0) (aget bytes (long offset)) 0)]
                                                  (or (== c 32) (== c 9)))
                                            (.advance this 1 true))
                                          (inc len)))]
                  (.close-unmatched this)
                  (let [^longs inf info
                        ^long tip0 tip
                        same (and (= data-list (aget inf (+ (* tip0 8) info-tag)))
                                  (== bullet (aget inf (+ (* tip0 8) info-a)))
                                  (== delimiter (aget inf (+ (* tip0 8) info-b))))]
                    (when-not same
                      (let [^long list (.add this (+ k-list (* (bit-or (if (zero? delimiter) 0 1) 2) 256)))
                            ^longs inf (.info-array this)]
                        (aset inf (+ (* list 8) info-tag) data-list)
                        (aset inf (+ (* list 8) info-a) bullet)
                        (aset inf (+ (* list 8) info-b) delimiter)
                        (.set-num doc list list-number)))
                    (let [^long item0 (.add this k-item)
                          ^longs inf (.info-array this)]
                      (aset inf (+ (* item0 8) info-tag) data-item)
                      (aset inf (+ (* item0 8) info-a) (+ marker-offset padding)))
                    :container)))))))))
  (start [this ^long container]
    (let [^bytes bs source
          ^jotdown.tree.Document d doc
          ^long end0 end
          ^long flags0 flags
          ^long next0 next
          ^long first (if (< next0 end0) (aget bs next0) 0)
          ^longs ns (.nodes-array d)
          paragraph (= t-paragraph (bit-and (aget ns (* container 11)) 0xff))]
      (if (>= (long indent) 4)
        (if (= t-paragraph (bit-and (aget ns (* (long tip) 11)) 0xff))
          :none
          (do (.advance this 4 true)
              (.close-unmatched this)
              (let [^long node (.add this k-code-block)
                    ^longs inf (.info-array this)]
                (aset inf (+ (* node 8) info-tag) data-indented))
              :leaf))
        (cond
          (or (<= 65 first 90) (<= 97 first 122)) :none
          (== first 62) (do (.advance-next this)
                            (.advance this 1 false)
                            (when (scan/is-space (if (< (long offset) end0) (aget bs (long offset)) 0))
                              (.advance this 1 true))
                            (.close-unmatched this)
                            (.add this k-quote)
                            :container)
          (== first 35) (.heading this)
          (or (== first 96) (== first 126)) (.fence this)
          (== first 36) (if (not (zero? (bit-and flags0 4))) (.fence this) :none)
          (== first 92) (if (and (not (zero? (bit-and flags0 4)))
                                 (== 91 (if (< (inc next0) end0) (aget bs (inc next0)) 0)))
                           (.display this)
                           :none)
          (== first 91) (if (not (zero? (bit-and flags0 8))) (.footnote this) :none)
          (== first 60) (.html-block this container)
          (== first 123) (if widgets (.logic-line this) :none)
          (== first 61) (if paragraph (.setext this container) :none)
          (== first 45) (let [tried (.table-block this container)]
                          (if (= :none tried)
                            (let [tried (.setext this container)]
                              (if (= :none tried)
                                (let [tried (.rule this)]
                                  (if (= :none tried) (.item this container) tried))
                                tried))
                            tried))
          (== first 42) (let [tried (.rule this)]
                          (if (= :none tried) (.item this container) tried))
          (== first 95) (.rule this)
          (or (== first 43) (<= 48 first 57)) (.item this container)
          (or (== first 124) (== first 58)) (.table-block this container)
          :else :none))))
  (continues [this ^longs ns ^long node-id]
    (let [^longs inf info
          ^long kind (bit-and (aget ns (* node-id 11)) 0xff)
          ^long data (aget inf (+ (* node-id 8) info-tag))]
      (cond
        (= kind t-quote)
        (if (or (> (long indent) 3) (not= 62 (byte-at source (long end) (long next))))
          :off
          (do (.advance-next this)
              (.advance this 1 false)
              (when (scan/is-space (byte-at source (long end) (long offset)))
                (.advance this 1 true))
              :on))

        (or (= kind t-paragraph) (= kind t-table))
        (if (= 1 blank) :off :on)

        (= kind t-list)
        :on

        (= data data-item)
        (cond
          (= 1 blank)
          (if (= tree/none (aget ns (+ (* node-id 11) 9)))
            :off
            (do (.advance-next this) :on))
          (>= (long indent) (aget inf (+ (* node-id 8) info-a)))
          (do (.advance this (aget inf (+ (* node-id 8) info-a)) true) :on)
          :else :off)

        (= data data-fence)
        (.fence-continues this node-id
                                   (+ (aget inf (+ (* node-id 8) info-a))
                                      (* (aget inf (+ (* node-id 8) info-b)) 4294967296))
                                   (aget inf (+ (* node-id 8) info-c)))

        (= data data-indented)
        (cond
          (>= (long indent) 4) (do (.advance this 4 true) :on)
          (= 1 blank) (do (.advance-next this) :on)
          :else :off)

        (= data data-html)
        (if (and (= 1 blank) (<= 6 (aget inf (+ (* node-id 8) info-a)) 7)) :off :on)

        (= data data-note)
        (cond
          (= 1 blank) (do (.advance-next this) :on)
          (>= (long indent) 4) (do (.advance this 4 true) :on)
          :else :off)

        :else :off)))
  (take-defs [this ^long node-id ^long start ^long end]
    (let [^jotdown.tree.Document d doc
          ^bytes bytes source
          ^long edge (alength bytes)
          ^longs inf info
          ^jotdown.tree.Buffer own-buf (.own-buffer d)
          ^bytes own-bs (.bytes-array own-buf)]
      (loop [^long start start]
        (cond
          (>= start end)
          (do (aset inf (+ (* node-id 8) info-filled) 0)
              false)

          :else
          (let [in-source? (< start edge)
                ^long first-byte (if in-source?
                                   (bit-and (aget bytes start) 0xff)
                                   (bit-and (aget own-bs (- start edge)) 0xff))]
            (if (not= first-byte 91)
              (if (or (== first-byte 32) (== first-byte 9) (== first-byte 10)
                      (== first-byte 13) (== first-byte 11) (== first-byte 12))
                (let [blank? (if in-source?
                               (scan/all-blank? bytes start (min end edge))
                               (let [^long e (- end edge)]
                                 (loop [^long i (- start edge)]
                                   (if (< i e)
                                     (if (scan/is-blank (bit-and (aget own-bs i) 0xff))
                                       (recur (inc i))
                                       false)
                                     true))))]
                  (when blank?
                    (aset inf (+ (* node-id 8) info-filled) 0))
                  (not blank?))
                true)
              (let [has-colon (if in-source?
                                (scan/has-label-colon? bytes start (min end edge))
                                (let [^long e (- end edge)]
                                  (loop [^long i (inc (- start edge))]
                                    (cond
                                      (>= (inc i) e) false
                                      (and (== (bit-and (aget own-bs i) 0xff) 93)
                                           (== (bit-and (aget own-bs (inc i)) 0xff) 58)) true
                                      :else (recur (inc i))))))]
                (if-not has-colon
                  true
                  (let [^String text (if in-source?
                                       (.text d start end)
                                       (String. ^bytes (.slice own-buf (- start edge) (- end edge))))]
                    (if-let [taken (refs/define! (.definitions this) (.getBytes text) own-buf edge)]
                      (do (.set-span-start d node-id (+ start (long taken)))
                          (recur (+ start (long taken))))
                      true))))))))))
  (parted [this ^long first]
    (let [^longs inf info
          ^long nxt (.next doc first)]
      (and (not= nxt tree/none)
           (not= (inc (aget inf (+ (* first 8) info-end-line)))
                 (aget inf (+ (* nxt 8) info-start-line))))))
  (tight [this ^long list-id]
    (loop [^long item (.first doc list-id)]
      (if (= item tree/none)
        true
        (if (.parted this item)
          false
          (let [loose (loop [^long block (.first doc item)]
                        (cond
                          (= block tree/none) false
                          (.parted this block) true
                          :else (recur (.next doc block))))]
            (if loose false (recur (.next doc item))))))))
  (fence [this]
    (let [^bytes bytes source
          ^long end0 end
          ^jotdown.tree.Document d doc
          ^long nx next
          ^long mark (aget bytes nx)
          ^long len (scan/run-at bytes nx mark)
          least (if (== mark 36) 2 3)]
      (if (or (< len least)
              (and (not= mark 126) (>= (scan/find-until bytes (+ nx len) end0 mark) 0)))
        :none
        (let [^long tr (scan/trimmed bytes (+ nx len) end0)
              ^long start (scan/lo tr)
              ^long end1 (scan/hi tr)
              ^long ind indent]
          (.close-unmatched this)
          (let [^long node (.add this k-code-block)
                ^longs inf info]
            (aset inf (+ (* node 8) info-tag) data-fence)
            (aset inf (+ (* node 8) info-a) mark)
            (aset inf (+ (* node 8) info-b) len)
            (aset inf (+ (* node 8) info-c) ind)
            (.set-extra d node start end1)
            (when (entity/escaped bytes start end1)
              (let [^long edge (alength bytes)
                    ^jotdown.tree.Buffer own-buf (.own-buffer d)
                    ^long from (+ edge (.length own-buf))]
                (entity/unescape bytes start end1 own-buf)
                (.set-extra d node from (+ edge (.length own-buf)))))
            (set! offset end0)
            (set! partial-tab 0)
            :leaf)))))
  (joins [this ^long node ^long end ^long start]
    (or (== end start)
        (and (< end start)
             (== t-paragraph (.tag doc node))
             (scan/all-space? source end start))))
  (own [this ^long node]
    (let [^jotdown.tree.Document d doc
          ^bytes bytes source
          ^longs inf info
          ^long edge (alength bytes)
          ^long tail (+ edge (.own-length d))
          ^long start (.span-start d node)
          ^long end (.span-end d node)
          ^long filled (aget inf (+ (* node 8) info-filled))]
      (aset inf (+ (* node 8) info-filled) 1)
      (when-not (and (== filled 1) (== end tail) (>= start edge))
        (when (== filled 1)
          (if (< start edge)
            (.write-source d start end)
            (.write-own d (- start edge) (- end edge))))
        (let [^long end1 (+ edge (.own-length d))]
          (.set-span d node tail end1)))))
  (closes [this ^long kind]
    (if (= angle-none (long angle))
      false
      (let [^bytes bytes source
            ^long start (min (long offset) (long end))
            ^long end0 end
            ^long from (if (= angle-at (long angle)) (max 0 (- (long angle-at) start)) 0)]
        (case kind
          1 (html-blocks/closes-verbatim bytes start end0)
          2 (html-blocks/holds bytes start end0 from html-comment-end)
          3 (html-blocks/holds bytes start end0 from html-pi-end)
          4 (html-blocks/holds bytes start end0 from html-decl-end)
          5 (html-blocks/holds bytes start end0 from html-cdata-end)
          false))))
  (ends? [this ^long kind]
    (let [^bytes bytes source
          ^long start (min (long offset) (long end))
          ^long end0 end]
      (case (long kind)
        8 (and (not (wtags/in-fence scan bytes start end0))
               (some? (wtags/line scan bytes start end0)))
        9 (do (set! logic (+ logic (long (first (wtags/logic-line bytes start end0)))))
              (<= logic 0))
        (.closes this kind))))
  (fence-indent [this ^long left]
    (loop [^long left left]
      (when (and (pos? left) (== 32 (byte-at source (long end) (long offset))))
        (.advance this 1 true)
        (recur (dec left))))
    :on)
  (fence-continues [this ^long node-id ^long packed ^long ind0]
    (let [^bytes bytes source
          ^long end0 end
          ^long nx next
          ^long mark (rem packed 4294967296)
          ^long len (quot packed 4294967296)]
      (if (and (<= (long indent) 3) (== mark (byte-at bytes end0 nx)))
        (let [^long run (scan/run-at bytes nx mark)]
          (if (and (>= run len) (scan/all-space? bytes (+ nx run) end0))
            (do (.finalize this node-id (long number)) :closed)
            (.fence-indent this ind0)))
        (.fence-indent this ind0))))
  (text-bytes [this ^long start ^long end]
    (let [^bytes bytes source
          ^long edge (alength bytes)]
      (if (< start edge)
        (Arrays/copyOfRange bytes start (min end edge))
        (.slice (.own-buffer doc) (- start edge) (- end edge)))))
  (formula-block [this ^long node-id ^long mark]
    (when (not (zero? (bit-and flags 4)))
      (let [^jotdown.tree.Document d doc
            ^bytes bytes source
            ^long edge (alength bytes)
            ^long is (.extra-start d node-id)
            ^long ie (.extra-end d node-id)
            ^long n (- ie is)
            math? (if (== mark 36)
                    true
                    (if (< is edge)
                      (and (>= n 4)
                           (== 109 (bit-and (aget bytes is) 0xff))
                           (== 97 (bit-and (aget bytes (+ is 1)) 0xff))
                           (== 116 (bit-and (aget bytes (+ is 2)) 0xff))
                           (== 104 (bit-and (aget bytes (+ is 3)) 0xff))
                           (or (== n 4)
                               (let [c (bit-and (aget bytes (+ is 4)) 0xff)]
                                 (or (== c 32) (== c 9) (== c 10) (== c 13)))))
                      (let [^bytes own (.bytes-array (.own-buffer d))
                            ^long o (- is edge)]
                        (and (>= n 4)
                             (== 109 (bit-and (aget own o) 0xff))
                             (== 97 (bit-and (aget own (+ o 1)) 0xff))
                             (== 116 (bit-and (aget own (+ o 2)) 0xff))
                             (== 104 (bit-and (aget own (+ o 3)) 0xff))
                             (or (== n 4)
                                 (let [c (bit-and (aget own (+ o 4)) 0xff)]
                                   (or (== c 32) (== c 9) (== c 10) (== c 13))))))))]
        (when math?
          (.set-kind d node-id k-math-block)
          (let [^long start (.span-start d node-id)
                ^long end1 (.span-end d node-id)
                ^long last (- end1 1)
                nl? (and (> end1 start)
                         (== 10 (if (< last edge)
                                  (bit-and (aget bytes last) 0xff)
                                  (bit-and (.byte-at ^jotdown.tree.Buffer (.own-buffer d)
                                                     (- last edge)) 0xff))))]
            (.set-span-end d node-id (if nl? last end1)))))))
  (trim-code [this ^long node-id ^long line-number]
    (let [^jotdown.tree.Document d doc
          ^longs inf info
          ^long start (.span-start d node-id)
          ^bytes text (.text-bytes this start (.span-end d node-id))
          ^long packed
          (loop [^long end0 (alength text) ^long blank 0]
            (if (pos? end0)
              (let [^long line-start (inc (or (last-index-of text 10 (- end0 2)) -1))]
                (if (scan/any-nonblank? text line-start end0)
                  (+ end0 (* blank 4294967296))
                  (recur line-start (inc blank))))
              (+ end0 (* blank 4294967296))))
          ^long cut (rem packed 4294967296)
          ^long blank (quot packed 4294967296)]
      (.set-span-end d node-id (+ start cut))
      (aset inf (+ (* node-id 8) info-end-line)
            (max (aget inf (+ (* node-id 8) info-start-line))
                 (max 0 (- line-number blank))))))
  (unlink-emptied [this ^long list-id]
    (let [^jotdown.tree.Document d doc
          ^longs inf info]
      (loop [^long item (.first d list-id)]
        (when (not= item tree/none)
          (loop [^long block (.first d item)]
            (when (not= block tree/none)
              (let [^long nxt (.next d block)]
                (when (and (= t-paragraph (.tag d block))
                           (zero? (aget inf (+ (* block 8) info-filled))))
                  (.unlink d block))
                (recur nxt))))
          (recur (.next d item))))))
  (advance-to-end [this]
    (set! offset end)
    (set! partial-tab 0)
    nil)
  (heading [this]
    (let [^bytes bytes source
          ^long end0 end
          ^jotdown.tree.Document d doc
          ^long nx next
          ^long level (scan/run-at bytes nx 35)]
      (if (or (> level 6)
              (and (< (+ nx level) end0) (not (scan/is-space (aget bytes (+ nx level))))))
        :none
        (do (.advance-next this)
            (.advance this level false)
            (.close-unmatched this)
            (let [^long node (.add this (+ k-heading (* (min level 6) 256)))
                  ^longs inf (.info-array this)
                  ^long tr (scan/trimmed bytes (long offset) (long end))
                  ^long start (dec (rem tr 4294967296))
                  ^long end1 (dec (quot tr 4294967296))
                  close (loop [^long close end1]
                          (if (and (> close start) (== 35 (aget bytes (dec close))))
                            (recur (dec close))
                            close))
                  ^long end2 (if (= close start)
                               start
                               (if (and (< close end1) (scan/is-space (aget bytes (dec close))))
                                 (let [^long tr2 (scan/trimmed bytes start close)]
                                   (dec (quot tr2 4294967296)))
                                 end1))]
              (.set-span d node start end2)
              (aset inf (+ (* node 8) info-filled) 1)
              (.advance-to-end this)
              :leaf)))))
  (display [this]
    (let [^bytes bytes source
          ^jotdown.tree.Document d doc
          ^long before offset
          ^long line-start (loop [^long i (dec before)]
                             (cond
                               (neg? i) 0
                               (let [c (aget bytes i)] (or (== c 10) (== c 13))) (inc i)
                               :else (recur (dec i))))]
      (if-let [found (formula/display bytes line-start before next)]
        (let [tex (nth found 0)
              ^long stop (long (nth found 1))
              ^long edge (alength bytes)]
          (.close-unmatched this)
          (let [^long node (.add this k-math-block)
                ^long from (+ edge (.own-length d))]
            (.write-string d tex)
            (.set-span d node from (+ edge (.own-length d)))
            (loop []
              (let [^long ending (scan/line-end bytes (long end))]
                (when (and (>= ending 0) (< ending stop))
                  (let [crlf (and (<= (+ ending 2) edge)
                                  (== 13 (aget bytes ending)) (== 10 (aget bytes (inc ending))))]
                    (set! end (+ ending 1 (if crlf 1 0)))
                    (set! number (inc number))
                    (recur)))))
            (set! end (let [^long e (scan/line-end bytes stop)] (if (< e 0) edge e)))
            (.finalize this node (long number))
            (.advance-to-end this)
            :leaf))
        :none)))
  (widget-block [this ^long kind]
    (.close-unmatched this)
    (let [^long node (.add this k-html-block)
          ^longs inf (.info-array this)]
      (aset inf (+ (* node 8) info-tag) data-html)
      (aset inf (+ (* node 8) info-a) kind)
      :leaf))
  (logic-line [this]
    (if (some? (wtags/logic-open source (long next) (long end)))
      (do (set! logic 0)
          (.widget-block this 9))
      :none))
  (html-block [this ^long container]
    (let [^bytes bytes source
          ^jotdown.tree.Document d doc
          widgets0 widgets
          ^long nx next
          ^long end0 end]
      (if-let [name (and widgets0
                         (wtags/opener (Arrays/copyOfRange bytes nx end0) (:blocks widgets0)))]
        (do (set! scan (wtags/scan-of name))
            (.widget-block this 8))
        (let [inline (and widgets0
                          (some? (wtags/opener (Arrays/copyOfRange bytes nx end0) (:inlines widgets0))))
              kind (html-blocks/opens bytes nx end0)]
          (if (nil? kind)
            :none
            (let [lazy (and (not= old-tip last-matched)
                            (= t-paragraph (.tag d (long tip))))]
              (if (and (= 7 kind) (or (= t-paragraph (.tag d container)) lazy inline))
                :none
                (do (.close-unmatched this)
                    (let [^long node (.add this k-html-block)
                          ^longs inf (.info-array this)]
                      (aset inf (+ (* node 8) info-tag) data-html)
                      (aset inf (+ (* node 8) info-a) kind)
                      :leaf)))))))))
  (setext [this ^long container]
    (let [^bytes bytes source
          ^jotdown.tree.Document d doc
          ^long rest-start next
          ^long mark (aget bytes rest-start)
          ^long run (scan/run-at bytes rest-start mark)]
      (if (or (not= t-paragraph (.tag d container))
              (not (rest-is-blank bytes (+ rest-start run) (long end))))
        :none
        (do (.close-unmatched this)
            (if-not (.take-defs this container (.span-start d container) (.span-end d container))
              :none
              (do (.set-kind d container (+ k-heading (* (if (== mark 61) 1 2) 256)))
                  (.advance-to-end this)
                  :leaf))))))
  (rule [this]
    (if (zero? (scan/line-rule? source (long next) (long end)))
      :none
      (do (.close-unmatched this)
          (.add this k-rule)
          (.advance-to-end this)
          :leaf)))
  (table-block [this ^long container]
    (let [^bytes bytes source
          ^jotdown.tree.Document d doc
          ^long rest-start next
          ^long end0 end]
      (if (or (zero? (bit-and flags 1)) (not= t-paragraph (.tag d container)))
        :none
        (let [shaped (scan/delimiter-shaped? bytes rest-start end0)
              item (and (== 45 (aget bytes rest-start))
                        (< (inc rest-start) end0)
                        (scan/is-space (aget bytes (inc rest-start)))
                        (not (rest-is-blank bytes (+ rest-start 2) end0)))
              piped (>= (scan/find-until bytes rest-start end0 124) 0)]
          (if (or (not shaped) item (not piped))
            :none
            (let [^long first (count (.aligns-vector d))
                  ^longs out (long-array (+ 2 (* 2 (inc (quot (- end0 rest-start) 2)))))
                  ^long n (table/cells-into bytes rest-start end0 out)
                  valid (loop [^long i 0 ok true]
                          (if (< i n)
                            (if-let [align (table/align bytes (aget out (* 2 i))
                                                         (aget out (inc (* 2 i))))]
                              (do (.push-align d align) (recur (inc i) ok))
                              (recur (inc i) false))
                            ok))
                  ^long columns (- (count (.aligns-vector d)) first)
                  ^long span-start (.span-start d container)
                  ^long span-end (.span-end d container)
                  ^bytes text (.text-bytes this span-start span-end)
                  ^long tlen (alength text)
                  ^long body-len (if (and (pos? tlen) (== 10 (aget text (dec tlen))))
                                   (dec tlen)
                                   tlen)
                  ^long line (inc (or (last-index-of text 10 (dec body-len)) -1))
                  ^longs hout (long-array (+ 2 (* 2 (inc (quot (- body-len line) 2)))))
                  ^long headers (table/cells-into text line body-len hout)
                  ^long hr (scan/trimmed text line body-len)
                  ^long h-start (dec (rem hr 4294967296))
                  ^long h-end (dec (quot hr 4294967296))
                  lone (and (= 1 (- h-end h-start)) (== 124 (aget text h-start)))]
              (if (or (not valid) lone (not= headers columns))
                (do (.truncate-aligns d first) :none)
                (do (.close-unmatched this)
                    (let [^long header-start (+ span-start line)
                          ^long table-id (if (zero? line)
                                           (do (.set-kind d container k-table) container)
                                           (do (.set-span-end d container header-start)
                                               (.finalize this container (max 0 (- (long number) 2)))
                                               (let [^long tid (.add this k-table)
                                                     ^longs inf (.info-array this)]
                                                 (aset inf (+ (* tid 8) info-start-line) (dec (long number)))
                                                 tid)))
                          ^longs inf (.info-array this)]
                      (.set-num d table-id first)
                      (.set-extra d table-id columns 0)
                      (.set-span d table-id 0 0)
                      (let [^long row (.node this table-id k-row-head
                                             (+ header-start (* (+ span-start body-len) 4294967296)))]
                        (aset ^longs (.info-array this) (+ (* row 8) info-open) 0))
                      (.advance-to-end this)
                      :leaf)))))))))
  (footnote [this]
    (let [^bytes bytes source
          ^long end0 end
          ^long nx next]
      (if (not= 94 (byte-at bytes end0 (inc nx)))
        :none
        (let [^long start (+ nx 2)
              ^long stop (notes/stop bytes start end0)
              name (notes/label bytes start stop)]
          (if (or (nil? name) (not= 58 (byte-at bytes end0 (inc stop))))
            :none
            (do (.advance-next this)
                (.advance this (- (+ stop 2) nx) false)
                (while (scan/is-space (byte-at bytes end0 (long offset)))
                  (.advance this 1 true))
                (.close-unmatched this)
                (let [^long node (.add this k-footnote)
                      ^longs inf (.info-array this)]
                  (aset inf (+ (* node 8) info-tag) data-note)
                  (notes/define! notes-atom name node)
                  :container)))))))
  (line-end [this ^long line-start ^long line-end]
    (set! old-tip tip)
    (set! offset line-start)
    (set! end line-end)
    (set! column 0)
    (set! blank 0)
    (set! partial-tab 0)
    (set! number (inc number))
    (let [^jotdown.tree.Document d doc
          ^bytes bs source
          ^longs inf info
          ^longs ns (.nodes-array d)
          ^long container (loop [^long container 0]
                            (let [^long last0 (aget ns (+ (* container 11) 10))]
                              (if (or (= last0 tree/none)
                                      (zero? (aget inf (+ (* last0 8) info-open))))
                                container
                                (do
                                  (let [^long off0 offset
                                        ^long end0 end]
                                    (if (or (>= off0 end0)
                                            (let [c (aget bs off0)]
                                              (and (not= c 32) (not= c 9))))
                                      (do (set! blank (if (>= off0 end0) 1 0))
                                          (set! next off0)
                                          (set! next-column column)
                                          (set! indent 0))
                                      (.find-next-nonspace this bs)))
                                  (let [go (.continues this ns last0)]
                                    (cond
                                      (= go :on) (recur last0)
                                      (= go :off) (aget ns (+ (* last0 11) 6))
                                      :else -1))))))]
      (when (not= container -1)
        (set! last-matched container)
        (let [^long kind (bit-and (aget ns (* container 11)) 0xff)]
          (loop [^long container container
                 leaf (or (= kind t-code-block) (= kind t-html-block))]
            (if leaf
              (.place this container)
              (do
                (let [^long off0 offset
                      ^long end0 end]
                  (if (or (>= off0 end0)
                          (let [c (aget bs off0)]
                            (and (not= c 32) (not= c 9))))
                    (do (set! blank (if (>= off0 end0) 1 0))
                        (set! next off0)
                        (set! next-column column)
                        (set! indent 0))
                    (.find-next-nonspace this bs)))
                (let [started (if (= 1 blank) :none (.start this container))]
                  (case started
                    :none (do (set! offset (long next))
                              (set! column (long next-column))
                              (set! partial-tab 0)
                              (.place this container))
                    :container (recur (long tip) false)
                    :leaf (recur (long tip) true)))))))))))


(defn- info-at
  "^longs slot `slot` of the block `node`."
  [^longs info ^long node ^long slot]
  (aget info (+ (* node info-size) slot)))

(defn- set-info
  [^longs info ^long node ^long slot ^long value]
  (aset info (+ (* node info-size) slot) value))

;; ---- The cursor --------------------------------------------------------------

(defn- byte-at
  "The byte at `at`, or 0 past the line's end. A NUL in the text itself is no
  marker of any block, so it reads as the text it is."
  [^bytes bytes ^long end ^long at]
  (if (< at end) (aget bytes at) 0))



;; ---- Adding the line to a block ---------------------------------------------





;; ---- Reading the lines -------------------------------------------------------













(defn- rest-is-blank
  [^bytes bytes ^long from ^long to]
  (scan/all-space? bytes from to))

























;; ---- A block closed ----------------------------------------------------------















;; ---- The pass ----------------------------------------------------------------

(defn read
  "The document `doc` (empty but for its root) read into blocks as `reads` has
  it, their inlines unread. The definitions its links may name and its
  footnotes are kept in the atoms the pass holds."
  [^jotdown.tree.Document doc reads]
  (let [^bytes source (.source-bytes doc)
        info (long-array (* info-size (max 64 (quot (alength source) 56))))
        flags (+ (if (:gfm reads) 1 0) (if (:forms reads) 2 0) (if (:math reads) 4 0)
                   (if (and (:gfm reads) (not (false? (:footnotes reads)))) 8 0))
        b (Blocks. source doc info (refs/refs) (notes/notes) flags (:widgets reads)
                   nil
                   0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
    (aset info info-open 1)
    (aset info info-start-line 1)
    (aset info info-end-line 1)
    (.lines b)
    b))
