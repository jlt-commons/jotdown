(ns jotdown.tree
  "The tree a text is read into: every node in one arena, each naming its place
  in the text it was read from. A node's text is a cut of the source wherever
  the source holds it as it is shown, so reading a document copies only what had
  to change (an entity, a line inside a quote).

  A node is one index into the arena: eleven parallel arrays, a field each, as
  the Rust crate keeps one `Vec<Raw>`. Its text is two offsets into the source,
  a UTF-8 byte array, or into the one buffer the parser writes what it had to
  change into, addressed right after the source: a document is a handful of
  arrays that grow, not one a node. The tree's operations are methods on the
  `Document`, reading its fields directly; from outside, a field read through
  `(.f doc)` costs a fraction of a microsecond on jolt where a method call costs
  nanoseconds, so the arena is reached through its methods.

  A text has about a block for 48 of its bytes, and a block's text an inline for
  8 of its bytes when it is full of marks; a text shorter than 4096 bytes is
  given the room for all its nodes at once."
  (:import [java.util Arrays]))

(def none
  "No node: the end of a list of siblings, a node with no children."
  -1)

(def block
  "A text has about a block for this many of its bytes: what the block pass
  makes room for."
  48)

(def inline
  "And a block's text an inline for this many of its bytes, when it is full of
  marks."
  8)

(def short-limit
  "A text shorter than this is given the room for all its nodes at once."
  4096)

(def most
  "A text is read up to here, in characters: the tree keeps a place in 32 bits."
  (bit-shift-left 1 30))

;; ---- Kinds ----------------------------------------------------------------

(def kind-names
  "Every kind by its tag, as the reader names it."
  [:document :paragraph :heading :rule :quote :list :item :code-block :html-block
   :table :row :cell :text :soft-break :hard-break :emphasis :strong :strike :code
   :link :image :html :callout :steps :tabs :tab :stats :pros :cons :details
   :sources :math :math-block :footnote-ref :footnotes :footnote :component :logic
   :branch :value :color])

(def kind-tags
  "Every kind's tag, by the keyword that names it."
  (zipmap kind-names (range (count kind-names))))

(defn kind
  "A kind as the arena keeps it: its tag, its payload above the first eight bits."
  ^long [tag payload]
  (bit-or (kind-tags tag) (bit-shift-left payload 8)))

(defn tag-of
  "The tag of a kind as the arena keeps it."
  ^long [kept]
  (bit-and 0xff kept))

(defn payload-of
  "What a kind carries beyond its name: a heading's level, a list's flags."
  ^long [kept]
  (unsigned-bit-shift-right kept 8))

(defn name-of
  "The keyword a kept kind names."
  ^clojure.lang.Keyword [kept]
  (nth kind-names (bit-and 0xff kept)))

(defn form?
  "Whether the kind is one of the forms of an agent's reply, or a tab of one."
  [tag]
  (case tag
    (:callout :steps :tabs :tab :stats :pros :cons :details :sources) true
    false))

(defn own-text?
  "Whether a node of this kind has text of its own (`text` is it); empty for the
  rest."
  [tag]
  (case tag
    (:text :code :code-block :html :html-block :math :math-block :logic :value) true
    false))

(def aligns
  "How a table's column is aligned, as its arena payload names it."
  [:none :left :center :right])

(def tasks
  "Whether a list item is a task, and whether it is done."
  [:none :todo :done])

(def callouts
  "A callout's kind, as GitHub's alerts name them."
  [:note :tip :important :warning :caution])

(def palette
  "The palette a colour's hue is one of; a node keeps its place, from 1."
  ["red" "orange" "yellow" "green" "teal" "blue" "purple" "pink" "gray"])

;; ---- The parser's own text ------------------------------------------------

;; A growable UTF-8 text, addressed by byte: what the parser writes itself.
(deftype Buffer [^:unsynchronized-mutable ^bytes bytes ^:unsynchronized-mutable ^long len]
  Object
  (toString [this] (.string this 0 len))

  (length [this] len)

  (capacity [this] (alength bytes))

  (byte-at [this ^long at] (aget bytes at))

  (room-for [this ^long free]
    (when (> (+ len free) (alength bytes))
      (set! bytes (Arrays/copyOf bytes (max (+ len free) (* 2 (alength bytes))))))
    this)

  (append-byte [this ^long b]
    (.room-for this 1)
    (aset bytes len b)
    (set! len (inc len))
    this)

  (append-bytes [this ^bytes from ^long start ^long end]
    (let [n (- end start)]
      (.room-for this n)
      (System/arraycopy from start bytes len n)
      (set! len (+ len n))
      this))

  (append-string [this ^String text]
    (let [from (.getBytes text)]
      (.append-bytes this from 0 (alength from))))

  (append-char [this ^long c]
    "The code point `c` in UTF-8."
    (.room-for this 4)
    (let [n len]
      (cond
        (< c 0x80)
        (do (aset bytes n c)
            (set! len (inc n)))
        (< c 0x800)
        (do (aset bytes n (bit-or 0xc0 (unsigned-bit-shift-right c 6)))
            (aset bytes (inc n) (bit-or 0x80 (bit-and 0x3f c)))
            (set! len (+ n 2)))
        (< c 0x10000)
        (do (aset bytes n (bit-or 0xe0 (unsigned-bit-shift-right c 12)))
            (aset bytes (+ n 1) (bit-or 0x80 (bit-and 0x3f (unsigned-bit-shift-right c 6))))
            (aset bytes (+ n 2) (bit-or 0x80 (bit-and 0x3f c)))
            (set! len (+ n 3)))
        :else
        (do (aset bytes n (bit-or 0xf0 (unsigned-bit-shift-right c 18)))
            (aset bytes (+ n 1) (bit-or 0x80 (bit-and 0x3f (unsigned-bit-shift-right c 12))))
            (aset bytes (+ n 2) (bit-or 0x80 (bit-and 0x3f (unsigned-bit-shift-right c 6))))
            (aset bytes (+ n 3) (bit-or 0x80 (bit-and 0x3f c)))
            (set! len (+ n 4)))))
    this)

  (truncate [this ^long n]
    (set! len (min len n))
    this)

  (slice [this ^long start ^long end]
    (Arrays/copyOfRange bytes start (min end len)))

  (string [this ^long start ^long end]
    (if (and (<= 0 start) (<= start end) (<= end len))
      (String. ^bytes (Arrays/copyOfRange bytes start end))
      "")))

(defn buffer
  "An empty buffer with room for `capacity` bytes."
  [capacity]
  (Buffer. (byte-array capacity) 0))

;; ---- The document ---------------------------------------------------------

(deftype Document [^:unsynchronized-mutable ^longs kinds
                   ^:unsynchronized-mutable ^longs span-s
                   ^:unsynchronized-mutable ^longs span-e
                   ^:unsynchronized-mutable ^longs extra-s
                   ^:unsynchronized-mutable ^longs extra-e
                   ^:unsynchronized-mutable ^longs nums
                   ^:unsynchronized-mutable ^longs parents
                   ^:unsynchronized-mutable ^longs prevs
                   ^:unsynchronized-mutable ^longs nexts
                   ^:unsynchronized-mutable ^longs firsts
                   ^:unsynchronized-mutable ^longs lasts
                   ^:unsynchronized-mutable ^long count
                   ^String src
                   ^bytes bytes
                   ^:unsynchronized-mutable own
                   ^:unsynchronized-mutable titles
                   ^:unsynchronized-mutable aligns]
  ;; A document read: its nodes and the text they are cut from. `kinds` holds
  ;; each node's kind; `span` its own text; `extra` a second text (a fence's
  ;; info, a link's destination, a form's title); `num` a number (a list's first,
  ;; a link's title as one more than its place in `titles`, a table's first
  ;; alignment); then its relatives. Every offset is a byte of the source, or of
  ;; the own text addressed right after it.
  Object
  (toString [this] (str "#jotdown/document<" count " nodes>"))

  (node-count [this] count)

  (capacity [this] (alength kinds))

  (source [this] src)

  (source-bytes [this] bytes)

  (source-length [this] (alength bytes))

  (kinds-array [this] kinds)

  (own-buffer [this] own)

  (titles-vector [this] titles)

  (aligns-vector [this] aligns)

  (grow-to [this ^long cap]
    (set! kinds (Arrays/copyOf kinds cap))
    (set! span-s (Arrays/copyOf span-s cap))
    (set! span-e (Arrays/copyOf span-e cap))
    (set! extra-s (Arrays/copyOf extra-s cap))
    (set! extra-e (Arrays/copyOf extra-e cap))
    (set! nums (Arrays/copyOf nums cap))
    (set! parents (Arrays/copyOf parents cap))
    (set! prevs (Arrays/copyOf prevs cap))
    (set! nexts (Arrays/copyOf nexts cap))
    (set! firsts (Arrays/copyOf firsts cap))
    (set! lasts (Arrays/copyOf lasts cap))
    this)

  (reserve-exact [this ^long free]
    (when (> (+ count free) (alength kinds))
      (.grow-to this (+ count free)))
    this)

  (grow [this ^long free]
    (let [cap (max (+ count free) (* 2 (alength kinds)) 32)]
      (set! kinds (Arrays/copyOf kinds cap))
      (set! span-s (Arrays/copyOf span-s cap))
      (set! span-e (Arrays/copyOf span-e cap))
      (set! extra-s (Arrays/copyOf extra-s cap))
      (set! extra-e (Arrays/copyOf extra-e cap))
      (set! nums (Arrays/copyOf nums cap))
      (set! parents (Arrays/copyOf parents cap))
      (set! prevs (Arrays/copyOf prevs cap))
      (set! nexts (Arrays/copyOf nexts cap))
      (set! firsts (Arrays/copyOf firsts cap))
      (set! lasts (Arrays/copyOf lasts cap))
      this))

  (reserve [this ^long free]
    (when (> (+ count free) (alength kinds))
      (.grow this free))
    this)

  (kind [this ^long id] (aget kinds id))

  (tag [this ^long id] (bit-and 0xff (aget kinds id)))

  (num [this ^long id] (aget nums id))

  (parent [this ^long id] (aget parents id))

  (prev [this ^long id] (aget prevs id))

  (next [this ^long id] (aget nexts id))

  (first [this ^long id] (aget firsts id))

  (last [this ^long id] (aget lasts id))

  (span-start [this ^long id] (aget span-s id))

  (span-end [this ^long id] (aget span-e id))

  (extra-start [this ^long id] (aget extra-s id))

  (extra-end [this ^long id] (aget extra-e id))

  (set-kind [this ^long id ^long kept] (aset kinds id kept) this)

  (set-tag [this ^long id ^long tag] (aset kinds id (bit-or tag (bit-and 0xffffff00 (aget kinds id)))) this)

  (set-num [this ^long id ^long n] (aset nums id n) this)

  (set-span [this ^long id ^long start ^long end]
    (aset span-s id start)
    (aset span-e id end)
    this)

  (set-span-start [this ^long id ^long start] (aset span-s id start) this)

  (set-span-end [this ^long id ^long end] (aset span-e id end) this)

  (set-extra [this ^long id ^long start ^long end]
    (aset extra-s id start)
    (aset extra-e id end)
    this)

  (set-parent [this ^long id ^long v] (aset parents id v) this)

  (set-prev [this ^long id ^long v] (aset prevs id v) this)

  (set-next [this ^long id ^long v] (aset nexts id v) this)

  (set-first [this ^long id ^long v] (aset firsts id v) this)

  (set-last [this ^long id ^long v] (aset lasts id v) this)

  (make [this ^long kept ^long start ^long end]
    (when (== count (alength kinds))
      (.grow this 1))
    (let [id count]
      (aset kinds id kept)
      (aset span-s id start)
      (aset span-e id end)
      (aset extra-s id 0)
      (aset extra-e id 0)
      (aset nums id 0)
      (aset parents id none)
      (aset prevs id none)
      (aset nexts id none)
      (aset firsts id none)
      (aset lasts id none)
      (set! count (inc id))
      id))

  (append [this ^long parent ^long child]
    (let [last (aget lasts parent)]
      (aset parents child parent)
      (aset prevs child last)
      (aset nexts child none)
      (if (== last none)
        (aset firsts parent child)
        (aset nexts last child))
      (aset lasts parent child))
    this)

  (push [this ^long parent ^long kept ^long start ^long end]
    (let [id (.make this kept start end)]
      (.append this parent id)
      id))

  (unlink [this ^long node]
    (let [parent (aget parents node)
          prev (aget prevs node)
          next (aget nexts node)]
      (if (== prev none)
        (when (not= parent none)
          (aset firsts parent next))
        (aset nexts prev next))
      (if (== next none)
        (when (not= parent none)
          (aset lasts parent prev))
        (aset prevs next prev))
      (aset parents node none)
      (aset prevs node none)
      (aset nexts node none)
      this))

  (insert-after [this ^long sibling ^long node]
    (let [parent (aget parents sibling)
          next (aget nexts sibling)]
      (aset parents node parent)
      (aset prevs node sibling)
      (aset nexts node next)
      (aset nexts sibling node)
      (if (== next none)
        (when (not= parent none)
          (aset lasts parent node))
        (aset prevs next node))
      this))

  (adopt [this ^long into ^long from ^long until]
    (loop [child (aget nexts from)]
      (when (and (not= child none) (not= child until))
        (let [next (aget nexts child)]
          (.unlink this child)
          (.append this into child)
          (recur next))))
    this)

  (text [this ^long start ^long end]
    (let [edge (alength bytes)]
      (if (< start edge)
        (if (and (<= 0 start) (<= start end) (<= end edge))
          (String. ^bytes (Arrays/copyOfRange bytes start end))
          "")
        (.string own (- start edge) (- end edge)))))

  (own-text [this ^long start ^long end]
    (.string own start end))

  (own-length [this] (.length own))

  (own-capacity [this] (.capacity own))

  (room [this]
    (when (zero? (.capacity own))
      (set! own (buffer (+ (quot (alength bytes) 16) 64))))
    this)

  (write-bytes [this ^bytes from ^long start ^long end]
    (.append-bytes own from start end)
    this)

  (write-source [this ^long start ^long end]
    (.append-bytes own bytes start end)
    this)

  (write-char [this ^long c]
    (.append-char own c)
    this)

  (write-string [this ^String text]
    (.append-string own text)
    this)

  (truncate-own [this ^long length]
    (.truncate own length)
    this)

  (replace-own [this other]
    (set! own other)
    this)

  (push-title [this ^long start ^long end]
    (set! titles (conj titles [start end]))
    (clojure.core/count titles))

  (title [this ^long at]
    (nth titles at nil))

  (push-align [this align]
    (set! aligns (conj aligns align))
    this)

  (truncate-aligns [this ^long n]
    (set! aligns (subvec aligns 0 n))
    this))

(defn- arena
  "^longs with room for `n` nodes."
  [n]
  (long-array n))

(defn document
  "An empty document over `text`, which is cut where the tree can keep a place,
  on a character's boundary."
  [^String text]
  (let [cut (if (< (.length text) most) text (subs text 0 most))
        bytes (.getBytes cut)
        room (if (< (alength bytes) short-limit) inline block)
        n (+ (quot (alength bytes) room) 32)
        doc (Document. (arena n) (arena n) (arena n) (arena n) (arena n) (arena n)
                       (arena n) (arena n) (arena n) (arena n) (arena n)
                       0 cut bytes (buffer 0) [] [])]
    ;; The root, whose children are the document's blocks.
    (.make doc (kind :document 0) 0 0)
    doc))

;; ---- A node, as its reader walks it ---------------------------------------

(deftype Node [doc ^long id]
  Object
  (toString [this] (str "#jotdown/node<" (name (name-of (.kind doc id))) ">"))

  (document [this] doc)

  (index [this] id)

  (kind-long [this] (.kind doc id))

  (kind [this] (name-of (.kind doc id)))

  (payload [this] (payload-of (.kind doc id)))

  (text [this]
    (if (own-text? (name-of (.kind doc id)))
      (.text doc (.span-start doc id) (.span-end doc id))
      ""))

  (span-text [this]
    (.text doc (.span-start doc id) (.span-end doc id)))

  (info [this]
    (if (= :code-block (name-of (.kind doc id)))
      (.text doc (.extra-start doc id) (.extra-end doc id))
      ""))

  (dest [this]
    (let [k (name-of (.kind doc id))]
      (if (or (= :link k) (= :image k))
        (.text doc (.extra-start doc id) (.extra-end doc id))
        "")))

  (title [this]
    (let [k (name-of (.kind doc id))]
      (cond
        (or (= :link k) (= :image k))
        (let [at (dec (.num doc id))]
          (if (neg? at)
            ""
            (let [[start end] (.title doc at)]
              (.text doc start end))))
        (form? k) (.text doc (.extra-start doc id) (.extra-end doc id))
        :else "")))

  (name [this]
    (let [k (name-of (.kind doc id))]
      (cond
        (or (= :component k) (= :logic k))
        (.text doc (.extra-start doc id) (.extra-end doc id))
        (= :color k)
        (let [hue (dec (.num doc id))]
          (if (and (<= 0 hue) (< hue (count palette)))
            (nth palette hue)
            ""))
        :else "")))

  (start [this] (.num doc id))

  (aligns [this]
    (if (= :table (name-of (.kind doc id)))
      (let [first (.num doc id)
            columns (.extra-start doc id)]
        (mapv #(nth aligns %) (take columns (drop first (.aligns-vector doc)))))
      []))

  (first-child [this]
    (let [child (.first doc id)]
      (when (not= child none)
        (Node. doc child))))

  (next [this]
    (let [next (.next doc id)]
      (when (not= next none)
        (Node. doc next))))

  (children [this]
    (loop [child (.first doc id) found ()]
      (if (== child none)
        (reverse found)
        (recur (.next doc child) (conj found (Node. doc child)))))))

(defn node
  "The node at `id` of `doc`."
  [doc id]
  (Node. doc id))

(defn root
  "The document itself, whose children are its blocks."
  [doc]
  (Node. doc 0))
