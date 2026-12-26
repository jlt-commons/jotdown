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
          id (.node-count d)
          ^longs inf0 info
          ^longs inf (if (> (* (inc id) 8) (alength inf0))
                       (let [grown (Arrays/copyOf inf0 (* 8 (max (* 2 (inc id)) (+ id 32))))]
                         (set! info grown)
                         grown)
                       inf0)
          at (* id 8)
          line-number number]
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
    (let [end0 end
          offset0 offset
          column0 column
          r (scan-spaces bytes offset0 end0 column0)
          next0 (bit-and r 0xffffffff)
          column1 (unsigned-bit-shift-right r 32)]
      (set! blank (if (>= next0 end0) 1 0))
      (set! next next0)
      (set! next-column column1)
      (set! indent (- column1 column0))
      nil))
  (advance-next [this]
    (set! offset next)
    (set! column next-column)
    (set! partial-tab 0)
    nil)
  (advance [this ^long count columns]
    (if columns
      (loop [left count at offset col column partial 0]
        (if (and (pos? left) (< at end))
          (if (== 9 (aget source at))
            (let [to-tab (- 4 (rem col 4))
                  partial? (> to-tab left)
                  step (min to-tab left)]
              (recur (- left step)
                     (if partial? at (inc at))
                     (+ col step)
                     (if partial? 1 0)))
            (recur (dec left) (inc at) (inc col) 0))
          (do (set! offset at)
              (set! column col)
              (set! partial-tab partial)
              nil)))
      (loop [left count at offset col column]
        (if (and (pos? left) (< at end))
          (if (== 9 (aget source at))
            (recur (dec left) (inc at) (+ col (- 4 (rem col 4))))
            (recur (dec left) (inc at) (inc col)))
          (do (set! offset at)
              (set! column col)
              (set! partial-tab 0)
              nil))))
    nil)
  (fenced-lines [this ^long start]
    (let [tip0 tip
          ^longs inf info
          ^jotdown.tree.Document d doc
          ^bytes bs source
          len (alength bs)]
      (if (or (not= (aget inf (+ (* tip0 8) info-tag)) data-fence)
              (not= 0 (aget inf (+ (* tip0 8) info-c)))
              (not= 0 (.parent d tip0))
              (and (= 1 (aget inf (+ (* tip0 8) info-filled)))
                   (not= (.span-end d tip0) start)))
        start
        (let [mark (aget inf (+ (* tip0 8) info-a))
              [line0 taken]
              (loop [ln start taken 0]
                (if (< ln len)
                  (let [spaces (loop [i ln]
                                 (if (and (< i (min len (+ ln 3))) (== 32 (aget bs i)))
                                   (recur (inc i))
                                   i))
                        lend (scan/line-end bs ln)]
                    (if (or (and (< spaces len) (== mark (aget bs spaces)))
                            (< lend 0)
                            (not= 10 (aget bs lend)))
                      [ln taken]
                      (recur (inc lend) (inc taken))))
                  [ln taken]))]
          (when (pos? taken)
            (let [from (if (= 1 (aget inf (+ (* tip0 8) info-filled))) (.span-start d tip0) start)]
              (.set-span d tip0 from line0)
              (aset inf (+ (* tip0 8) info-filled) 1)
              (set! number (+ number taken))))
          line0))))
  (angled [this ^long start]
    (let [^longs inf info
          tip0 tip
          kind (aget inf (+ (* tip0 8) info-a))]
      (or (and (= data-html (aget inf (+ (* tip0 8) info-tag))) (<= 1 kind 5))
          (loop [i start]
            (cond
              (or (>= i (min (+ start 4) (alength source))) (not= 32 (aget source i)))
              (== 60 (scan/byte-of source i))
              :else (recur (inc i)))))))
  (close-unmatched [this]
    (when (not= old-tip last-matched)
      (let [^jotdown.tree.Document d doc
            ^longs ns (.nodes-array d)]
        (while (not= old-tip last-matched)
          (let [parent (aget ns (+ (* old-tip 11) 6))]
            (.finalize this old-tip (dec number))
            (set! old-tip parent))))))
  (add-line [this]
    (let [^jotdown.tree.Document d doc
          ^bytes bs source
          ^longs inf info
          tip0 tip
          edge (alength bs)
          pad (if (= 1 partial-tab)
                (do (set! offset (inc offset))
                    (- 4 (rem column 4)))
                0)
          start0 (min offset end)
          end0 end
          span-start (aget (.nodes-array d) (+ (* tip0 11) 1))
          span-end (aget (.nodes-array d) (+ (* tip0 11) 2))
          filled0 (aget inf (+ (* tip0 8) info-filled))
          kind0 (bit-and (aget (.nodes-array d) (* tip0 11)) 0xff)
          ending (cond
                   (and (< end0 edge) (== 10 (aget bs end0))) 1
                   (>= end0 edge) (if (or (= kind0 t-paragraph) (= kind0 t-html-block)) 0 nil)
                   :else nil)
          in-source (and ending
                         (zero? pad)
                         (or (zero? filled0)
                             (and (< span-start edge)
                                  (joins this d inf tip0 span-end start0))))]
      (if in-source
        (let [^longs ns (.nodes-array d)
              at (* tip0 11)]
          (aset ns (+ at 1) (if (zero? filled0) start0 span-start))
          (aset ns (+ at 2) (+ end0 ending))
          (aset inf (+ (* tip0 8) info-filled) 1))
        (do (own this tip0 d bs inf)
            (.room d)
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
          at (* node-id 11)
          above (aget ns (+ at 6))
          kind (bit-and (aget ns at) 0xff)
          last0 (aget ns (+ at 10))
          data (aget inf (+ (* node-id 8) info-tag))]
      (aset inf (* node-id 8) 0)
      (aset inf (+ (* node-id 8) info-end-line) line-number)
      (cond
        (= kind t-paragraph)
        (let [in-item (and (not= above tree/none)
                           (= t-item (bit-and (aget ns (* above 11)) 0xff)))
              start0 (aget ns (+ at 1))
              end0 (aget ns (+ at 2))
              ^bytes bs source
              edge (alength bs)
              plain (and (< start0 end0)
                         (let [c (if (< start0 edge)
                                   (aget bs start0)
                                   (.byte-at ^jotdown.tree.Buffer (.own-buffer d) (- start0 edge)))]
                           (and (not= c 91)
                                (not (or (== c 32) (== c 9) (== c 10)
                                         (== c 13) (== c 11) (== c 12))))))]
          (when (and (not plain)
                     (not (definitions this node-id start0 end0))
                     (not in-item))
            (.unlink d node-id)))

        (= data data-indented)
        (trim-code this node-id line-number)

        (and (= data data-html) (<= 8 (aget inf (+ (* node-id 8) info-a)) 9))
        (aset ns at (if (= 8 (aget inf (+ (* node-id 8) info-a))) k-component k-logic))

        (= data data-fence)
        (formula-block this node-id (aget inf (+ (* node-id 8) info-a)))

        (= kind t-list)
        (let [payload (unsigned-bit-shift-right (aget ns at) 8)
              tight? (tight this node-id)]
          (aset ns at (+ (tree/kind-tags :list) (* (bit-or (bit-and 1 payload) (if tight? 2 0)) 256)))
          (unlink-emptied this node-id)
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
          len (alength bs)]
      (loop [start 0]
        (when (< start len)
          (if (.angled this start)
            (let [r (scan/line-end-and bs start 62)
                  end0 (scan/lo r)
                  first (scan/hi r)]
              (set! angle (if (< first 0) angle-none angle-at))
              (set! angle-at (max first 0))
              (.line-end this start (if (< end0 0) len end0)))
            (do (set! angle angle-unknown)
                (.line-end this start (let [end0 (scan/line-end bs start)]
                                         (if (< end0 0) len end0)))))
          (let [end0 end
                crlf (and (<= (+ end0 2) len) (== 13 (aget bs end0)) (== 10 (aget bs (inc end0))))
                start (min len (+ end0 1 (if crlf 1 0)))]
            (recur (.fenced-lines this start)))))
      (while (not= 0 tip)
        (.finalize this tip number))
      (.finalize this 0 number))
    nil)
  (add [this ^long kept]
    (let [^jotdown.tree.Document d doc
          kept-tag (bit-and 0xff kept)]
      (loop []
        (let [^longs ns (.nodes-array d)
              tip0 tip
              tip-kind (bit-and (aget ns (* tip0 11)) 0xff)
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
          ^longs ns (.nodes-array d)]
      (if (and (not= old-tip last-matched) (== 0 blank)
               (= t-paragraph (bit-and (aget ns (* tip 11)) 0xff)))
        (.add-line this)
        (do (.close-unmatched this)
            (let [kind (bit-and (aget ns (* container 11)) 0xff)]
              (if (or (= kind t-code-block) (= kind t-html-block) (= kind t-paragraph))
                (let [opened (== (aget inf0 (+ (* container 8) info-start-line)) number)
                      data (aget inf0 (+ (* container 8) info-tag))]
                  (when-not (and (= data data-fence) opened)
                    (.add-line this)
                    (when (and (= data data-html)
                               (ends? this (aget inf0 (+ (* container 8) info-a))))
                      (.finalize this container number))))
                (when (and (< offset end) (== 0 blank))
                  (if (= kind t-table)
                    (let [row (.node this container k-row (tree/pack-span offset end))]
                      (aset ^longs (.info-array this) (+ (* row 8) info-open) 0))
                    (do (.add this k-paragraph)
                        (.advance-next this)
                        (.add-line this))))))))
      nil))
  (item [this ^long container]
    (let [^bytes bytes source
          end0 end
          rs next
          first0 (aget bytes rs)
          bullet? (or (== first0 42) (== first0 43) (== first0 45))
          digits (if bullet? rs
                   (loop [i rs]
                     (if (and (< i end0) (scan/is-ascii-digit (aget bytes i)))
                       (recur (inc i))
                       i)))
          n (if bullet? 1 (- digits rs))
          delimiter (if bullet? 0 (byte-at bytes end0 digits))
          valid? (or bullet?
                     (and (pos? n) (<= n 9)
                          (or (== delimiter 46) (== delimiter 41))))
          len (if bullet? 1 (inc n))
          bullet (if bullet? first0 0)
          number (if bullet?
                   0
                   (loop [i rs num 0]
                     (if (< i digits)
                       (recur (inc i) (+ (* num 10) (- (aget bytes i) 48)))
                       num)))]
      (if (or (not valid?)
              (and (< (+ rs len) end0)
                   (not (scan/is-space (aget bytes (+ rs len))))))
        :none
        (let [empty (rest-is-blank bytes (+ rs len) end0)]
          (if (and (= t-paragraph (bit-and (aget (.nodes-array doc) (* container 11)) 0xff))
                   (or empty (and (not= 0 delimiter) (not= 1 number))))
            :none
            (let [marker-offset indent]
              (.advance-next this)
              (.advance this len true)
              (let [column0 column
                    offset0 offset]
                (while (and (< (- column column0) 5) (scan/is-space (byte-at bytes end0 offset)))
                  (.advance this 1 true))
                (let [spaces (- column column0)
                      padding (if (and (<= 1 spaces 4) (< offset end0))
                                (+ len spaces)
                                (do (set! column column0)
                                    (set! offset offset0)
                                    (set! partial-tab 0)
                                    (when (scan/is-space (byte-at bytes end0 offset))
                                      (.advance this 1 true))
                                    (inc len)))]
                  (.close-unmatched this)
                  (let [^longs inf info
                        tip0 tip
                        same (and (= data-list (aget inf (+ (* tip0 8) info-tag)))
                                  (== bullet (aget inf (+ (* tip0 8) info-a)))
                                  (== delimiter (aget inf (+ (* tip0 8) info-b))))]
                    (when-not same
                      (let [list (.add this (tree/kind :list (bit-or (if (not= 0 delimiter) 1 0) 2)))
                            ^longs inf (.info-array this)]
                        (aset inf (+ (* list 8) info-tag) data-list)
                        (aset inf (+ (* list 8) info-a) bullet)
                        (aset inf (+ (* list 8) info-b) delimiter)
                        (.set-num doc list number)))
                    (let [item0 (.add this k-item)
                          ^longs inf (.info-array this)]
                      (aset inf (+ (* item0 8) info-tag) data-item)
                      (aset inf (+ (* item0 8) info-a) (+ marker-offset padding)))
                    :container)))))))))
  (start [this ^long container]
    (let [^bytes bs source
          ^jotdown.tree.Document d doc
          end0 end
          flags0 flags
          next0 next
          first (byte-at bs end0 next0)
          ^longs ns (.nodes-array d)
          paragraph (= t-paragraph (bit-and (aget ns (* container 11)) 0xff))]
      (if (>= indent 4)
        (if (= t-paragraph (bit-and (aget ns (* tip 11)) 0xff))
          :none
          (do (.advance this 4 true)
              (.close-unmatched this)
              (let [node (.add this k-code-block)
                    ^longs inf (.info-array this)]
                (aset inf (+ (* node 8) info-tag) data-indented))
              :leaf))
        (case first
          62 (do (.advance-next this)
                 (.advance this 1 false)
                 (when (scan/is-space (byte-at bs end0 offset))
                   (.advance this 1 true))
                 (.close-unmatched this)
                 (.add this k-quote)
                 :container)
          35 (heading this)
          (96 126) (fence this)
          36 (if (not (zero? (bit-and flags0 4))) (fence this) :none)
          92 (if (and (not (zero? (bit-and flags0 4))) (== 91 (byte-at bs end0 (inc next0))))
               (display this)
               :none)
          91 (if (not (zero? (bit-and flags0 1))) (footnote this) :none)
          60 (html this container)
          123 (if widgets (logic-line this) :none)
          61 (if paragraph (setext this container) :none)
          45 (let [tried (table this container)]
               (if (= :none tried)
                 (let [tried (setext this container)]
                   (if (= :none tried)
                     (let [tried (rule this)]
                       (if (= :none tried) (.item this container) tried))
                     tried))
                 tried))
          42 (let [tried (rule this)]
               (if (= :none tried) (.item this container) tried))
          95 (rule this)
          (43 48 49 50 51 52 53 54 55 56 57) (.item this container)
          (124 58) (table this container)
          :none))))
  (continues [this ^longs ns ^long node-id]
    (let [kind (bit-and (aget ns (* node-id 11)) 0xff)
          data (aget info (+ (* node-id 8) info-tag))]
      (cond
        (= kind t-quote)
        (if (or (> indent 3) (not= 62 (byte-at source end next)))
          :off
          (do (.advance-next this)
              (.advance this 1 false)
              (when (scan/is-space (byte-at source end offset))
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
          (>= indent (aget info (+ (* node-id 8) info-a)))
          (do (.advance this (aget info (+ (* node-id 8) info-a)) true) :on)
          :else :off)

        (= data data-fence)
        (fence-continues this node-id (aget info (+ (* node-id 8) info-a))
                         (aget info (+ (* node-id 8) info-b))
                         (aget info (+ (* node-id 8) info-c)))

        (= data data-indented)
        (cond
          (>= indent 4) (do (.advance this 4 true) :on)
          (= 1 blank) (do (.advance-next this) :on)
          :else :off)

        (= data data-html)
        (if (and (= 1 blank) (<= 6 (aget info (+ (* node-id 8) info-a)) 7)) :off :on)

        (= data data-note)
        (cond
          (= 1 blank) (do (.advance-next this) :on)
          (>= indent 4) (do (.advance this 4 true) :on)
          :else :off)

        :else :off)))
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
          container (loop [container 0]
                      (let [last0 (aget ns (+ (* container 11) 10))]
                        (if (or (= last0 tree/none)
                                (zero? (aget inf (+ (* last0 8) info-open))))
                          container
                          (do (.find-next-nonspace this bs)
                              (let [go (.continues this ns last0)]
                                (cond
                                  (= go :on) (recur last0)
                                  (= go :off) (aget ns (+ (* last0 11) 6))
                                  :else -1))))))]
      (when (not= container -1)
        (set! last-matched container)
        (let [kind (bit-and (aget ns (* container 11)) 0xff)]
          (loop [container container
                 leaf (or (= kind t-code-block) (= kind t-html-block))]
            (if leaf
              (.place this container)
              (do (.find-next-nonspace this bs)
                  (let [started (if (= 1 blank) :none (.start this container))]
                    (case started
                      :none (do (.advance-next this) (.place this container))
                      :container (recur tip false)
                      :leaf (recur tip true)))))))))))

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

(defn- advance-to-end
  [^Blocks b]
  (set! (.offset b) (.end b))
  (set! (.partial-tab b) 0))

;; ---- Adding the line to a block ---------------------------------------------

(defn- joins
  "Whether a line at `start` goes on a text that ends at `end` in the source:
  right after it, or after an indent a paragraph drops anyway."
  [^Blocks b ^jotdown.tree.Document doc ^longs info ^long node ^long end ^long start]
  (or (== end start)
      (and (< end start)
           (== (.tag doc node) t-paragraph)
           (scan/all-space? (.source b) end start))))

(defn- own
  "The text of `node` moved to the end of the document's own text, where it can
  grow."
  [^Blocks b ^long node ^jotdown.tree.Document doc ^bytes bytes ^longs info]
  (let [edge (alength bytes)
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

;; ---- Reading the lines -------------------------------------------------------

(defn- all-closed
  [^Blocks b]
  (== (.old-tip b) (.last-matched b)))

(def ^:private html-comment-end (.getBytes "-->"))
(def ^:private html-pi-end (.getBytes "?>"))
(def ^:private html-decl-end (.getBytes ">"))
(def ^:private html-cdata-end (.getBytes "]]>"))

(defn- closes
  "Whether the line holds what closes an HTML block of `kind`, one of the first
  five."
  [^Blocks b ^long kind]
  (if (= angle-none (.angle b))
    false
    (let [^bytes bytes (.source b)
          start (min (.offset b) (.end b))
          end (.end b)
          from (if (= angle-at (.angle b)) (max 0 (- (.angle-at b) start)) 0)]
      (case kind
        1 (html-blocks/closes-verbatim bytes start end)
        2 (html-blocks/holds bytes start end from html-comment-end)
        3 (html-blocks/holds bytes start end from html-pi-end)
        4 (html-blocks/holds bytes start end from html-decl-end)
        5 (html-blocks/holds bytes start end from html-cdata-end)
        false))))

(defn- ends?
  "Whether the line ends the block of `kind` open as the tip: one of the first
  five kinds of HTML block, a component (8) or a block of logic (9)."
  [^Blocks b ^long kind]
  (let [^bytes bytes (.source b)
        start (min (.offset b) (.end b))
        end (.end b)]
    (case (long kind)
      8 (and (not (wtags/in-fence (.scanner b) bytes start end))
             (some? (wtags/line (.scanner b) bytes start end)))
      9 (do (set! (.logic b) (+ (.logic b) (first (wtags/logic-line bytes start end))))
            (<= (.logic b) 0))
      (closes b kind))))

(defn- fence-indent
  "The fence's own indent is taken off each line of its code."
  [^Blocks b ^long indent]
  (let [^bytes bytes (.source b)
        end (.end b)]
    (loop [left indent]
      (when (and (pos? left) (== 32 (byte-at bytes end (.offset b))))
        (.advance b 1 true)
        (recur (dec left))))
  :on))

(defn- fence-continues
  [^Blocks b ^long node-id ^long mark ^long len ^long indent]
  (let [^bytes bytes (.source b)
        end (.end b)]
    (if (and (<= (.indent b) 3) (== mark (byte-at bytes end (.next b))))
      (let [run (scan/run-at bytes (.next b) mark)]
        (if (and (>= run len) (scan/all-space? bytes (+ (.next b) run) end))
          (do (.finalize b node-id (.number b)) :closed)
          (fence-indent b indent)))
      (fence-indent b indent))))



(defn- rest-is-blank
  [^bytes bytes ^long from ^long to]
  (scan/all-space? bytes from to))

(defn- last-index-of
  [^bytes text ^long byte ^long from]
  (loop [i from]
    (if (neg? i)
      nil
      (if (== byte (aget text i)) i (recur (dec i))))))

(defn- heading
  [^Blocks b]
  (let [^bytes bytes (.source b)
        end (.end b)
        ^jotdown.tree.Document doc (.document b)
        level (scan/run-at bytes (.next b) 35)]
    (if (or (> level 6)
            (and (< (+ (.next b) level) end) (not (scan/is-space (aget bytes (+ (.next b) level))))))
      :none
      (do (.advance-next b)
          (.advance b level false)
          (.close-unmatched b)
          (let [node (.add b (tree/kind :heading (min level 6)))
                ^longs info (.info-array b)
                tr (scan/trimmed bytes (.offset b) (.end b))
                start (scan/lo tr)
                end (scan/hi tr)
                ;; A closing run of `#`s is not part of the heading when a space comes before it.
                close (loop [close end]
                        (if (and (> close start) (== 35 (aget bytes (dec close))))
                          (recur (dec close))
                          close))
                end (if (= close start)
                      start
                      (if (and (< close end) (scan/is-space (aget bytes (dec close))))
                        (scan/hi (scan/trimmed bytes start close))
                        end))]
            (.set-span doc node start end)
            (set-info info node info-filled 1)
            (advance-to-end b)
            :leaf)))))

(defn- fence
  [^Blocks b]
  (let [^bytes bytes (.source b)
        end (.end b)
        ^jotdown.tree.Document doc (.document b)
        mark (aget bytes (.next b))
        len (scan/run-at bytes (.next b) mark)
        ;; A formula's fence is two dollars or more; a backtick's or a dollar's has
        ;; none of its marks after it on its line, so `$$x$$` is a formula in a paragraph.
        least (if (== mark 36) 2 3)]
    (if (or (< len least)
            (and (not= mark 126) (>= (scan/find-until bytes (+ (.next b) len) end mark) 0)))
      :none
      (let [tr (scan/trimmed bytes (+ (.next b) len) (.end b))
            start (scan/lo tr)
            end (scan/hi tr)
            indent (.indent b)]
        (.close-unmatched b)
        (let [node (.add b k-code-block)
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
  [^Blocks b]
  (let [^bytes bytes (.source b)
        ^jotdown.tree.Document doc (.document b)
        before (.offset b)
        line-start (loop [i (dec before)]
                     (cond
                       (neg? i) 0
                       (let [c (aget bytes i)] (or (== c 10) (== c 13))) (inc i)
                       :else (recur (dec i))))]
    (if-let [[tex stop] (formula/display bytes line-start before (.next b))]
      (do (.close-unmatched b)
          (let [node (.add b k-math-block)]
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
            (.finalize b node (.number b))
            (advance-to-end b)
            :leaf))
      :none)))

(defn- widget-block
  "A component (8) or a block of logic (9), kept whole as a block of HTML is."
  [^Blocks b ^long kind]
  (.close-unmatched b)
  (let [node (.add b k-html-block)
        ^longs info (.info-array b)]
    (set-info info node info-tag data-html)
    (set-info info node info-a kind)
    :leaf))

(defn- logic-line
  "`{#each …}` or `{#if …}` alone on its line opens a block of logic."
  [^Blocks b]
  (if (some? (wtags/logic-open (.source b) (.next b) (.end b)))
    (do (set! (.logic b) 0)
        (widget-block b 9))
    :none))

(defn- html
  [^Blocks b ^long container]
  (let [^bytes bytes (.source b)
        ^jotdown.tree.Document doc (.document b)
        widgets (.widgets-list b)]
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
              (do (.close-unmatched b)
                  (let [node (.add b k-html-block)
                        ^longs info (.info-array b)]
                    (set-info info node info-tag data-html)
                    (set-info info node info-a kind)
                    :leaf)))))))))

(defn- setext
  "A line of `=` or `-` under a paragraph makes it a heading."
  [^Blocks b ^long container]
  (let [^bytes bytes (.source b)
        ^jotdown.tree.Document doc (.document b)
        rest-start (.next b)
        mark (aget bytes rest-start)
        run (scan/run-at bytes rest-start mark)]
    (if (or (not= t-paragraph (.tag doc container))
            (not (rest-is-blank bytes (+ rest-start run) (.end b))))
      :none
      (do (.close-unmatched b)
          (if-not (definitions b container (.span-start doc container) (.span-end doc container))
            :none
            (do (.set-kind doc container (tree/kind :heading (if (== mark 61) 1 2)))
                (advance-to-end b)
                :leaf))))))

(defn- rule
  [^Blocks b]
  (let [^bytes bytes (.source b)]
    (if (zero? (scan/line-rule? bytes (.next b) (.end b)))
      :none
      (do (.close-unmatched b)
          (.add b k-rule)
          (advance-to-end b)
          :leaf))))



(defn- table
  "A delimiter row under a paragraph's last line, with as many cells as that
  line, makes the line a table's header."
  [^Blocks b ^long container]
  (let [^bytes bytes (.source b)
        ^jotdown.tree.Document doc (.document b)
        rest-start (.next b)
        end (.end b)]
    (if (or (zero? (bit-and (.flags b) 1)) (not= t-paragraph (.tag doc container)))
      :none
      (let [shaped (scan/delimiter-shaped? bytes rest-start end)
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
                ^longs out (long-array (+ 2 (* 2 (inc (quot (- end rest-start) 2)))))
                n (table/cells-into bytes rest-start end out)
                valid (loop [i 0 ok true]
                        (if (< i n)
                          (if-let [align (table/align bytes (aget out (* 2 i)) (aget out (inc (* 2 i))))]
                            (do (.push-align doc align) (recur (inc i) ok))
                            (recur (inc i) false))
                          ok))
                columns (- (count (.aligns-vector doc)) first)
                span-start (.span-start doc container)
                span-end (.span-end doc container)
                ^bytes text (.getBytes ^String (.text doc span-start span-end))
                body-len (if (and (pos? (alength text)) (== 10 (aget text (dec (alength text)))))
                           (dec (alength text))
                           (alength text))
                line (inc (or (last-index-of text 10 (dec body-len)) -1))
                hout (long-array (+ 2 (* 2 (inc (quot (- body-len line) 2)))))
                headers (table/cells-into text line body-len hout)
                hr (scan/trimmed text line body-len)
                h-start (scan/lo hr)
                h-end (scan/hi hr)
                ;; A header that is a pipe alone has no cell to head a column with.
                lone (and (= 1 (- h-end h-start)) (== 124 (aget text h-start)))]
            (if (or (not valid) lone (not= headers columns))
              (do (.truncate-aligns doc first) :none)
              (do (.close-unmatched b)
                  (let [header-start (+ span-start line)
                        table-id (if (zero? line)
                                   (do (.set-kind doc container k-table) container)
                                   ;; The lines above the header stay a paragraph.
                                   (do (.set-span-end doc container header-start)
                                       (.finalize b container (max 0 (- (.number b) 2)))
                                       (let [table-id (.add b k-table)
                                             ^longs info (.info-array b)]
                                         (set-info info table-id info-start-line (dec (.number b)))
                                         table-id)))
                        ^longs info (.info-array b)]
                    (.set-num doc table-id first)
                    (.set-extra doc table-id columns 0)
                    (.set-span doc table-id 0 0)
                    (let [row (.node b table-id k-row-head (tree/pack-span header-start (+ span-start body-len)))]
                      (set-info (.info-array b) row info-open 0))
                    (advance-to-end b)
                    :leaf)))))))))

(defn- footnote
  [^Blocks b]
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
          (do (.advance-next b)
              (.advance b (- (+ stop 2) (.next b)) false)
              ;; The spaces after the colon are the marker's: what follows is the
              ;; definition's text.
              (while (scan/is-space (byte-at bytes end (.offset b)))
                (.advance b 1 true))
              (.close-unmatched b)
              (let [node (.add b k-footnote)
                    ^longs info (.info-array b)]
                (set-info info node info-tag data-note)
                (notes/define! (.footnotes b) name node)
                :container)))))))

;; ---- A block closed ----------------------------------------------------------

(defn- text-bytes
  "The text of `span` as bytes, whether the source holds it or the own text does."
  [^Blocks b ^jotdown.tree.Document doc ^long start ^long end]
  (let [^bytes bytes (.source b)
        edge (alength bytes)]
    (if (< start edge)
      (Arrays/copyOfRange bytes start (min end edge))
      (.slice (.own-buffer doc) (- start edge) (- end edge)))))

(defn- definitions
  "The definitions a paragraph starts with, taken out of it: whether any text is
  left."
  [^Blocks b ^long node-id ^long start ^long end]
  (let [^jotdown.tree.Document doc (.document b)
        ^bytes bytes (.source b)
        edge (alength bytes)]
    (loop [start start]
      (cond
        (>= start end)
        (do (set-info (.info-array b) node-id info-filled 0)
            false)

        :else
        (let [in-source? (< start edge)
              first-byte (if in-source?
                           (aget bytes start)
                           (.byte-at ^jotdown.tree.Buffer (.own-buffer doc) (- start edge)))]
          (if (not= first-byte 91)
            ;; Most paragraphs start with a letter: nothing to define, not blank.
            (if (or (== first-byte 32) (== first-byte 9) (== first-byte 10)
                    (== first-byte 13) (== first-byte 11) (== first-byte 12))
              (let [blank? (if in-source?
                             (scan/all-blank? bytes start (min end edge))
                             (let [^jotdown.tree.Buffer own-buf (.own-buffer doc)
                                   e (- end edge)]
                               (loop [i (- start edge)]
                                 (if (< i e)
                                   (if (scan/is-blank (.byte-at own-buf i))
                                     (recur (inc i))
                                     false)
                                   true))))]
                (when blank?
                  (set-info (.info-array b) node-id info-filled 0))
                (not blank?))
              true)
            ;; A definition has its colon right after its label: most bracketed text has none.
            (let [^jotdown.tree.Buffer own-buf (.own-buffer doc)
                  has-colon (if in-source?
                              (scan/has-label-colon? bytes start (min end edge))
                              (let [e (- end edge)]
                                (loop [i (inc (- start edge))]
                                  (cond
                                    (>= (inc i) e) false
                                    (and (== (.byte-at own-buf i) 93)
                                         (== (.byte-at own-buf (inc i)) 58)) true
                                    :else (recur (inc i))))))]
              (if-not has-colon
                true
                (let [^String text (if in-source?
                                     (.text doc start end)
                                     (String. ^bytes (.slice own-buf (- start edge) (- end edge))))]
                  (if-let [taken (refs/define! (.definitions b) (.getBytes text) own-buf edge)]
                    (do (.set-span-start doc node-id (+ start taken))
                        (recur (+ start taken)))
                    true))))))))))

(defn- formula-block
  "A fence of dollars, or one whose language is `math`, is a formula where
  formulas are read: its text the LaTeX, with no line ending after it."
  [^Blocks b ^long node-id ^long mark]
  (when (not (zero? (bit-and (.flags b) 4)))
    (let [^jotdown.tree.Document doc (.document b)
          start (.span-start doc node-id)
          end (.span-end doc node-id)
          info-text (.text doc (.extra-start doc node-id) (.extra-end doc node-id))
          math (or (== mark 36)
                   (let [n (count info-text)
                         word-end (loop [i 0]
                                    (if (and (< i n)
                                             (let [c (.charAt ^String info-text i)]
                                               (not (or (= c \space) (= c \tab) (= c \newline) (= c \return)))))
                                      (recur (inc i))
                                      i))]
                     (and (= word-end 4)
                          (.startsWith ^String info-text "math"))))]
      (when math
        (.set-kind doc node-id k-math-block)
        (let [text (.text doc start end)]
          (.set-span-end doc node-id (- end (if (.endsWith ^String text "\n") 1 0))))))))

(defn- trim-code
  "An indented code block ends at its last line that is not blank, in its lines
  as in its text: a list judged by the blank lines between its blocks must see
  the ones after it."
  [^Blocks b ^long node-id ^long line-number]
  (let [^jotdown.tree.Document doc (.document b)
        ^longs info (.info-array b)
        start (.span-start doc node-id)
        ^bytes text (text-bytes b doc start (.span-end doc node-id))
        [cut blank]
        (loop [end (alength text) blank 0]
          (if (pos? end)
            (let [line-start (inc (or (last-index-of text 10 (- end 2)) -1))]
              (if (scan/any-nonblank? text line-start end)
                [end blank]
                (recur line-start (inc blank))))
            [end blank]))]
    (.set-span-end doc node-id (+ start cut))
    (set-info info node-id info-end-line
              (max (info-at info node-id info-start-line) (max 0 (- line-number blank))))))

(defn- unlink-emptied
  "The paragraphs of `list`'s items that were only definitions, taken out once
  it is judged."
  [^Blocks b ^long list-id]
  (let [^jotdown.tree.Document doc (.document b)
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
  [^Blocks b ^long first]
  (let [^jotdown.tree.Document doc (.document b)
        ^longs info (.info-array b)
        next (.next doc first)]
    (and (not= next tree/none)
         (not= (inc (info-at info first info-end-line)) (info-at info next info-start-line)))))

(defn- tight
  "A list is tight when no blank line parts its items, nor the blocks of any of
  them."
  [^Blocks b ^long list-id]
  (let [^jotdown.tree.Document doc (.document b)]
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
  [^jotdown.tree.Document doc reads]
  (let [^bytes source (.source-bytes doc)
        info (long-array (* info-size (max 64 (quot (alength source) 56))))
        flags (+ (if (:gfm reads) 1 0) (if (:forms reads) 2 0) (if (:math reads) 4 0))
        b (Blocks. source doc info (refs/refs) (notes/notes) flags (:widgets reads)
                   nil
                   0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)]
    (aset info info-open 1)
    (aset info info-start-line 1)
    (aset info info-end-line 1)
    (.lines b)
    b))
