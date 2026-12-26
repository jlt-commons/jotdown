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
  (:require [jolt.native :refer [native defnative]])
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
  (+ (kind-tags tag) (* payload 256)))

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

  (bytes-array [this] bytes)

  (room-for [this ^long free]
    (when (> (+ len free) (alength bytes))
      (set! bytes (Arrays/copyOf bytes (max (+ len free) (* 2 (alength bytes))))))
    this)

  (append-byte [this ^long b]
    (let [^long n len]
      (if (>= n (alength ^bytes bytes))
        (.room-for this 1))
      (let [^bytes bs bytes]
        (aset bs n b)
        (set! len (inc n))))
    this)

  (append-bytes [this ^bytes from ^long start ^long end]
    (let [^long n (- end start)
          ^long at len]
      (if (> (+ at n) (alength ^bytes bytes))
        (.room-for this n))
      (let [^bytes bs bytes]
        (System/arraycopy from start bs at n)
        (set! len (+ at n))))
    this)

  (append-string [this ^String text]
    (let [n (.length text)
          ascii? (loop [i 0]
                   (if (< i n)
                     (if (< (int (.charAt text i)) 0x80)
                       (recur (inc i))
                       false)
                     true))]
      (if ascii?
        (do (.room-for this n)
            (let [bs bytes
                  at len]
              (loop [i 0]
                (if (< i n)
                  (do (aset bs (+ at i) (int (.charAt text i)))
                      (recur (inc i)))
                  (set! len (+ at n)))))
            this)
        (let [from (.getBytes text)]
          (.append-bytes this from 0 (alength from))))))

  (append-from-within [this ^long start ^long end]
    (let [n (- end start)]
      (.room-for this n)
      (System/arraycopy bytes start bytes len n)
      (set! len (+ len n))
      this))

  (append-char [this ^long c]
    "The code point `c` in UTF-8."
    (let [n len]
      (when (> (+ n 4) (alength ^bytes bytes))
        (.room-for this 4)))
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

(defn inline-bytes
  "The bytes of every block under the root with inlines: a paragraph's, a heading's
  or a row's span."
  ^long [^longs nodes ^long count ^long t-paragraph ^long t-heading ^long t-row]
  (native ^:hold-gc [^longs nodes ^long count ^long t-paragraph ^long t-heading ^long t-row]
    (loop [id 0 total 0]
      (if (< id count)
        (let [at (* id 11)
              tag (bit-and (aget nodes at) 0xff)
              parent (aget nodes (+ at 6))]
          (if (and (not= parent -1)
                   (or (== tag t-paragraph) (== tag t-heading) (== tag t-row)))
            (let [s (aget nodes (+ at 1))
                  e (aget nodes (+ at 2))]
              (recur (inc id) (+ total (max 0 (- e s)))))
            (recur (inc id) total)))
        total))))

(def ^:private estimate-weights
  "Per-byte score for the inline node estimate, twice the nodes a byte's stop
  tends to make; 5 marks a mark run, whose next byte says whether it goes on."
  (let [t (byte-array 256)]
    (aset t 10 3)
    (aset t 96 2)
    (aset t 91 2)
    (aset t 93 2)
    (aset t 92 2)
    (aset t 60 2)
    (aset t 36 2)
    (aset t 123 2)
    (aset t 38 4)
    (aset t 42 5)
    (aset t 126 5)
    (aset t 95 5)
    (aset t 58 6)
    (aset t 33 2)
    t))

(defn inline-estimate
  "A cheap estimate of the nodes the inline pass will push for the inline blocks
  under the root, from the stop bytes in their text: the spans count too. Only
  the start of each block is scanned, scaled to its length."
  ^long [^longs nodes ^long count ^bytes source ^bytes own ^long own-len
         ^long t-paragraph ^long t-heading ^long t-row]
  (native ^:hold-gc [^longs nodes ^long count ^bytes source ^bytes own ^long own-len
                     ^long t-paragraph ^long t-heading ^long t-row ^bytes estimate-weights]
    (let [edge (alength source)]
      (loop [id 0 score 0]
        (if (< id count)
          (let [at (* id 11)
                tag (bit-and (aget nodes at) 0xff)
                parent (aget nodes (+ at 6))]
            (if (and (not= parent -1)
                     (or (== tag t-paragraph) (== tag t-heading) (== tag t-row)))
              (let [s (aget nodes (+ at 1))
                    e (aget nodes (+ at 2))
                    src-span (and (<= 0 s) (<= s e) (<= e edge))
                    own-span (and (not src-span)
                                  (>= s edge) (<= e (+ edge own-len)))]
                (if (or src-span own-span)
                  (let [bs (if src-span source own)
                        from (if src-span s (- s edge))
                        to (if src-span e (- e edge))
                        full (- to from)
                        sample (min full 64)
                        stop (+ from sample)
                        sc (loop [i from
                                  sc 0]
                             (if (< i stop)
                               (let [c (bit-and (aget bs i) 0xff)
                                     w (bit-and (aget estimate-weights c) 0xff)]
                                 (if (== w 5)
                                   (if (and (< (inc i) stop)
                                            (== (bit-and (aget bs (inc i)) 0xff) c))
                                     (recur (inc i) sc)
                                     (recur (inc i) (+ sc (if (== c 95) 1 5))))
                                   (recur (inc i) (+ sc w))))
                               sc))
                        weighted (if (> full sample)
                                   (quot (* sc full) sample)
                                   sc)]
                    (recur (inc id) (+ score 2 weighted)))
                  (recur (inc id) (+ score 2))))
              (recur (inc id) score)))
          (quot (+ score 65) 2))))))

(defn pack-span
  "Two document addresses, `start` and `end`, packed into one long for a method
  that takes no more than four arguments: the fast arity of a method call."
  ^long [^long start ^long end]
  (+ start (* end 4294967296)))

(defn buffer
  "An empty buffer with room for `capacity` bytes."
  [capacity]
  (Buffer. (byte-array capacity) 0))

;; ---- The document ---------------------------------------------------------

(def ^:private stride
  "Slots a node takes in the arena's one array."
  11)

(def ^:private f-kind 0)
(def ^:private f-span-s 1)
(def ^:private f-span-e 2)
(def ^:private f-extra-s 3)
(def ^:private f-extra-e 4)
(def ^:private f-num 5)
(def ^:private f-parent 6)
(def ^:private f-prev 7)
(def ^:private f-next 8)
(def ^:private f-first 9)
(def ^:private f-last 10)

(defn arena-make "A node of `kept` kind at `start` to `end`, with no place in the tree yet: the
  new count. A region, called from the Document's methods with its array and
  count passed in: a region captures fields only at a price."
  ^long [^longs nodes ^long count ^long kept ^long start ^long end]
  (native ^:hold-gc [^longs nodes ^long count ^long kept ^long start ^long end]
    (let [at (* count 11)]
      (aset nodes at kept)
      (aset nodes (+ at 1) start)
      (aset nodes (+ at 2) end)
      (aset nodes (+ at 6) -1)
      (aset nodes (+ at 7) -1)
      (aset nodes (+ at 8) -1)
      (aset nodes (+ at 9) -1)
      (aset nodes (+ at 10) -1))
    (inc count)))

(defn arena-push "A new last child of `parent` of `kept` kind at `start` to `end`: the node's id,
  and the new count as `[id count]`... the id, the count one more."
  ^long [^longs nodes ^long count ^long parent ^long kept ^long start ^long end]
  (native ^:hold-gc [^longs nodes ^long count ^long parent ^long kept ^long start ^long end]
    (let [at (* count 11)
          p-at (* parent 11)
          last (aget nodes (+ p-at 10))]
      (aset nodes at kept)
      (aset nodes (+ at 1) start)
      (aset nodes (+ at 2) end)
      (aset nodes (+ at 6) parent)
      (aset nodes (+ at 7) last)
      (aset nodes (+ at 8) -1)
      (aset nodes (+ at 9) -1)
      (aset nodes (+ at 10) -1)
      (if (== last -1)
        (aset nodes (+ p-at 9) count)
        (aset nodes (+ (* last 11) 8) count))
      (aset nodes (+ p-at 10) count))
    (inc count)))

(defn merge-texts!
  "Text nodes that follow each other in the tree and in the text, made one, in
  the subtree under `parent`. `text-tag` is the tag of a text node."
  [^Document doc ^long parent ^long text-tag]
  (let [^longs nodes (.nodes-array doc)]
    (native ^:hold-gc [^longs nodes ^long parent ^long text-tag]
      (loop [above parent node (aget nodes (+ (* parent 11) 9))]
        (if (== node -1)
          (when (not= above parent)
            (let [a-at (* above 11)]
              (recur (aget nodes (+ a-at 6)) (aget nodes (+ a-at 8)))))
          (let [n-at (* node 11)
                next (aget nodes (+ n-at 8))]
            (if (and (== text-tag (bit-and (aget nodes n-at) 0xff))
                     (not= next -1)
                     (let [x-at (* next 11)]
                       (and (== text-tag (bit-and (aget nodes x-at) 0xff))
                            (== (aget nodes (+ x-at 1)) (aget nodes (+ n-at 2))))))
              (let [x-at (* next 11)]
                (aset nodes (+ n-at 2) (aget nodes (+ x-at 2)))
                (let [p (aget nodes (+ x-at 6))
                      prev (aget nodes (+ x-at 7))
                      nx (aget nodes (+ x-at 8))]
                  (when (and (== prev -1) (not= p -1))
                    (aset nodes (+ (* p 11) 9) nx))
                  (when (not= prev -1)
                    (aset nodes (+ (* prev 11) 8) nx))
                  (when (and (== nx -1) (not= p -1))
                    (aset nodes (+ (* p 11) 10) prev))
                  (when (not= nx -1)
                    (aset nodes (+ (* nx 11) 7) prev))
                  (aset nodes (+ x-at 6) -1)
                  (aset nodes (+ x-at 7) -1)
                  (aset nodes (+ x-at 8) -1))
                (recur above (aget nodes (+ n-at 8))))
              (if (== -1 (aget nodes (+ n-at 9)))
                (recur above next)
                (recur node (aget nodes (+ n-at 9)))))))))))

(defn process-emphasis!
  "The emphasis matcher: the delimiters in `delims` (eight slots each) above
  `bottom` matched into emphasis nodes in `nodes`, from `node-count`; `lowest`
  is scratch for fourteen slots. The new node count in the low 32 bits and the
  new delimiter count in the high 32 bits, as one long."
  ^long [^longs nodes ^long node-count ^longs delims ^long delim-count ^long bottom
         ^longs lowest ^long k-strike ^long k-strong ^long k-emphasis]
  (native ^:hold-gc [^longs nodes ^long node-count ^longs delims ^long delim-count
                     ^long bottom ^longs lowest ^long k-strike ^long k-strong ^long k-emphasis]
    (dotimes [i 14] (aset lowest i bottom))
    (let [keep (if (== bottom -1) 0 (inc bottom))
          closer0 (if (== bottom -1) 0 (inc bottom))
          final-count
          (loop [closer closer0
                 count node-count]
            (if (or (== closer -1) (>= closer delim-count))
              count
              (let [cbase (* closer 8)
                    closes (aget delims (+ cbase 5))]
                (if (zero? closes)
                  (recur (aget delims (+ cbase 7)) count)
                  (let [opens (aget delims (+ cbase 4))
                        nxt (aget delims (+ cbase 7))
                        prev (aget delims (+ cbase 6))
                        c-mark (aget delims (+ cbase 1))
                        c-first (aget delims (+ cbase 3))
                        key (if (== c-mark 126)
                              (+ 11 c-first)
                              (+ (if (== c-mark 95) 0 6) (* opens 3) (rem c-first 3)))
                        lowest-at (aget lowest key)
                        found (loop [at prev]
                                (if (or (== at -1) (== at bottom) (== at lowest-at))
                                  -1
                                  (let [base (* at 8)
                                        open-mark (aget delims (+ base 1))
                                        open-opens (aget delims (+ base 4))
                                        odd (and (or (== 1 opens) (== 1 (aget delims (+ base 5))))
                                                 (not= 0 (rem c-first 3))
                                                 (== 0 (rem (+ (aget delims (+ base 3)) c-first) 3)))
                                        strike (or (not= open-mark 126)
                                                   (== (aget delims (+ base 2))
                                                       (aget delims (+ cbase 2))))]
                                    (if (and (== open-mark c-mark) (== 1 open-opens)
                                             (not odd) strike)
                                      at
                                      (recur (aget delims (+ base 6)))))))]
                    (if (>= found 0)
                      (let [obase (* found 8)
                            used (if (== c-mark 126)
                                   (aget delims (+ cbase 2))
                                   (if (and (>= (aget delims (+ obase 2)) 2)
                                            (>= (aget delims (+ cbase 2)) 2))
                                     2 1))
                            open-left (- (aget delims (+ obase 2)) used)
                            close-left (- (aget delims (+ cbase 2)) used)]
                        (aset delims (+ obase 2) open-left)
                        (aset delims (+ cbase 2) close-left)
                        (aset delims (+ obase 7) closer)
                        (aset delims (+ cbase 6) found)
                        (let [open (aget delims obase)
                              close (aget delims cbase)
                              after (aget delims (+ cbase 7))
                              kept (if (== c-mark 126)
                                     k-strike
                                     (if (== used 2) k-strong k-emphasis))
                              o-at (* open 11)
                              cl-at (* close 11)
                              n-at (* count 11)]
                          (aset nodes (+ o-at 2) (- (aget nodes (+ o-at 2)) used))
                          (aset nodes (+ cl-at 1) (+ (aget nodes (+ cl-at 1)) used))
                          (aset nodes n-at kept)
                          (aset nodes (+ n-at 1) 0)
                          (aset nodes (+ n-at 2) 0)
                          (aset nodes (+ n-at 3) 0)
                          (aset nodes (+ n-at 4) 0)
                          (aset nodes (+ n-at 5) 0)
                          (aset nodes (+ n-at 6) -1)
                          (aset nodes (+ n-at 7) -1)
                          (aset nodes (+ n-at 8) -1)
                          (aset nodes (+ n-at 9) -1)
                          (aset nodes (+ n-at 10) -1)
                          (loop [child (aget nodes (+ o-at 8))]
                            (when (and (not= child -1) (not= child close))
                              (let [ch-at (* child 11)
                                    next-child (aget nodes (+ ch-at 8))
                                    parent (aget nodes (+ ch-at 6))
                                    prev-ch (aget nodes (+ ch-at 7))
                                    nx (aget nodes (+ ch-at 8))]
                                (when (and (== prev-ch -1) (not= parent -1))
                                  (aset nodes (+ (* parent 11) 9) nx))
                                (when (not= prev-ch -1)
                                  (aset nodes (+ (* prev-ch 11) 8) nx))
                                (when (and (== nx -1) (not= parent -1))
                                  (aset nodes (+ (* parent 11) 10) prev-ch))
                                (when (not= nx -1)
                                  (aset nodes (+ (* nx 11) 7) prev-ch))
                                (let [last (aget nodes (+ n-at 10))]
                                  (aset nodes (+ ch-at 6) count)
                                  (aset nodes (+ ch-at 7) last)
                                  (aset nodes (+ ch-at 8) -1)
                                  (if (== last -1)
                                    (aset nodes (+ n-at 9) child)
                                    (aset nodes (+ (* last 11) 8) child))
                                  (aset nodes (+ n-at 10) child))
                                (recur next-child))))
                          (let [parent (aget nodes (+ o-at 6))
                                nx (aget nodes (+ o-at 8))]
                            (aset nodes (+ n-at 6) parent)
                            (aset nodes (+ n-at 7) open)
                            (aset nodes (+ n-at 8) nx)
                            (aset nodes (+ o-at 8) count)
                            (if (== nx -1)
                              (if (not= parent -1)
                                (aset nodes (+ (* parent 11) 10) count)
                                0)
                              (aset nodes (+ (* nx 11) 7) count)))
                          (when (== open-left 0)
                            (let [parent (aget nodes (+ o-at 6))
                                  prev-x (aget nodes (+ o-at 7))
                                  nx (aget nodes (+ o-at 8))]
                              (when (and (== prev-x -1) (not= parent -1))
                                (aset nodes (+ (* parent 11) 9) nx))
                              (when (not= prev-x -1)
                                (aset nodes (+ (* prev-x 11) 8) nx))
                              (when (and (== nx -1) (not= parent -1))
                                (aset nodes (+ (* parent 11) 10) prev-x))
                              (when (not= nx -1)
                                (aset nodes (+ (* nx 11) 7) prev-x))
                              (aset nodes (+ o-at 6) -1)
                              (aset nodes (+ o-at 7) -1)
                              (aset nodes (+ o-at 8) -1)))
                          (when (== close-left 0)
                            (let [parent (aget nodes (+ cl-at 6))
                                  prev-x (aget nodes (+ cl-at 7))
                                  nx (aget nodes (+ cl-at 8))]
                              (when (and (== prev-x -1) (not= parent -1))
                                (aset nodes (+ (* parent 11) 9) nx))
                              (when (not= prev-x -1)
                                (aset nodes (+ (* prev-x 11) 8) nx))
                              (when (and (== nx -1) (not= parent -1))
                                (aset nodes (+ (* parent 11) 10) prev-x))
                              (when (not= nx -1)
                                (aset nodes (+ (* nx 11) 7) prev-x))
                              (aset nodes (+ cl-at 6) -1)
                              (aset nodes (+ cl-at 7) -1)
                              (aset nodes (+ cl-at 8) -1)))
                          (when (== open-left 0)
                            (let [p (aget delims (+ obase 6))
                                  nx (aget delims (+ obase 7))]
                              (when (not= p -1)
                                (aset delims (+ (* p 8) 7) nx))
                              (when (not= nx -1)
                                (aset delims (+ (* nx 8) 6) p))))
                          (if (== close-left 0)
                            (do
                              (let [p (aget delims (+ cbase 6))
                                    nx (aget delims (+ cbase 7))]
                                (when (not= p -1)
                                  (aset delims (+ (* p 8) 7) nx))
                                (when (not= nx -1)
                                  (aset delims (+ (* nx 8) 6) p)))
                              (recur after (inc count)))
                            (recur closer (inc count)))))
                      (do
                        (aset lowest key prev)
                        (when (== opens 0)
                          (let [p (aget delims (+ cbase 6))
                                nx (aget delims (+ cbase 7))]
                            (when (not= p -1)
                              (aset delims (+ (* p 8) 7) nx))
                            (when (not= nx -1)
                              (aset delims (+ (* nx 8) 6) p))))
                        (recur nxt count))))))))]
      (let [new-delims (if (> delim-count keep) keep delim-count)]
        (when (and (> delim-count keep) (pos? keep))
          (aset delims (+ (* (dec keep) 8) 7) -1))
        (bit-or final-count (bit-shift-left new-delims 32))))))

(defn- arena-append
  "`child` as the last child of `parent`."
  [^longs nodes ^long parent ^long child]
  (native ^:hold-gc [^longs nodes ^long parent ^long child]
    (let [p-at (* parent 11)
          last (aget nodes (+ p-at 10))
          c-at (* child 11)]
      (aset nodes (+ c-at 6) parent)
      (aset nodes (+ c-at 7) last)
      (aset nodes (+ c-at 8) -1)
      (if (== last -1)
        (aset nodes (+ p-at 9) child)
        (aset nodes (+ (* last 11) 8) child))
      (aset nodes (+ p-at 10) child)
      nil)))

(defn- arena-unlink
  [^longs nodes ^long node]
  (native ^:hold-gc [^longs nodes ^long node]
    (let [at (* node 11)
          parent (aget nodes (+ at 6))
          prev (aget nodes (+ at 7))
          next (aget nodes (+ at 8))]
      (when (and (== prev -1) (not= parent -1))
        (aset nodes (+ (* parent 11) 9) next))
      (when (not= prev -1)
        (aset nodes (+ (* prev 11) 8) next))
      (when (and (== next -1) (not= parent -1))
        (aset nodes (+ (* parent 11) 10) prev))
      (when (not= next -1)
        (aset nodes (+ (* next 11) 7) prev))
      (aset nodes (+ at 6) -1)
      (aset nodes (+ at 7) -1)
      (aset nodes (+ at 8) -1)
      nil)))

(defn- arena-insert-after
  [^longs nodes ^long sibling ^long node]
  (native ^:hold-gc [^longs nodes ^long sibling ^long node]
    (let [s-at (* sibling 11)
          n-at (* node 11)
          parent (aget nodes (+ s-at 6))
          next (aget nodes (+ s-at 8))]
      (aset nodes (+ n-at 6) parent)
      (aset nodes (+ n-at 7) sibling)
      (aset nodes (+ n-at 8) next)
      (aset nodes (+ s-at 8) node)
      (when (and (== next -1) (not= parent -1))
        (aset nodes (+ (* parent 11) 10) node))
      (when (not= next -1)
        (aset nodes (+ (* next 11) 7) node))
      nil)))

(defn- arena-adopt
  "Every sibling after `from`, up to `until` (left where it is; -1 for all of
  them), moved under `into` in their order."
  [^longs nodes ^long into ^long from ^long until]
  (native ^:hold-gc [^longs nodes ^long into ^long from ^long until]
    (loop [child (aget nodes (+ (* from 11) 8))]
      (when (and (not= child -1) (not= child until))
        (let [ch-at (* child 11)
              next (aget nodes (+ ch-at 8))
              parent (aget nodes (+ ch-at 6))
              prev (aget nodes (+ ch-at 7))
              nx (aget nodes (+ ch-at 8))]
          (when (and (== prev -1) (not= parent -1))
            (aset nodes (+ (* parent 11) 9) nx))
          (when (not= prev -1)
            (aset nodes (+ (* prev 11) 8) nx))
          (when (and (== nx -1) (not= parent -1))
            (aset nodes (+ (* parent 11) 10) prev))
          (when (not= nx -1)
            (aset nodes (+ (* nx 11) 7) prev))
          (aset nodes (+ ch-at 6) -1)
          (aset nodes (+ ch-at 7) -1)
          (aset nodes (+ ch-at 8) -1)
          (let [i-at (* into 11)
                last (aget nodes (+ i-at 10))]
            (aset nodes (+ ch-at 6) into)
            (aset nodes (+ ch-at 7) last)
            (aset nodes (+ ch-at 8) -1)
            (if (== last -1)
              (aset nodes (+ i-at 9) child)
              (aset nodes (+ (* last 11) 8) child))
            (aset nodes (+ i-at 10) child))
          (recur next))))
    nil))

(deftype Document [^:unsynchronized-mutable ^longs nodes
                   ^:unsynchronized-mutable ^long count
                   ^String src
                   ^bytes bytes
                   ^:unsynchronized-mutable ^Buffer own
                   ^:unsynchronized-mutable titles
                   ^:unsynchronized-mutable aligns
                   ^:unsynchronized-mutable config]
  Object
  (toString [this] (str "#jotdown/document<" count " nodes>"))

  (node-count [this] count)

  (set-count [this ^long n] (set! count n) nil)

  (config [this] config)

  (set-config [this value] (set! config value) this)

  (capacity [this] (quot (alength ^longs nodes) stride))

  (source [this] src)

  (source-bytes [this] bytes)

  (source-length [this] (alength bytes))

  (nodes-array [this] nodes)

  (own-buffer [this] own)

  (titles-vector [this] titles)

  (aligns-vector [this] aligns)

  (grow-to [this ^long cap]
    (set! nodes (Arrays/copyOf ^longs nodes (* cap stride)))
    this)

  (reserve-exact [this ^long free]
    (let [^longs ns nodes ^long c count]
      (when (> (+ c free) (quot (alength ns) stride))
        (.grow-to this (+ c free))))
    this)

  (reserve [this ^long free]
    (let [^longs ns nodes ^long c count]
      (when (> (+ c free) (quot (alength ns) stride))
        (.grow-to this (max (+ c free) 32))))
    this)

  (make [this ^long kept ^long start ^long end]
    (let [^longs ns0 nodes
          ^long c count
          ^longs ns (if (> (* (inc c) 11) (alength ns0))
                      (let [cap (quot (alength ns0) 11)
                            grown (Arrays/copyOf ns0 (* 11 (max (inc c) (* 2 cap) 32)))]
                        (set! nodes grown)
                        grown)
                      ns0)
          new-count (arena-make ns c kept start end)]
      (set! count new-count)
      (dec new-count)))

  (append [this ^long parent ^long child]
    (let [^longs ns nodes] (arena-append ns parent child))
    this)

  (push [this ^long parent ^long kept ^long span]
    (let [^longs ns0 nodes
          ^long c count
          ^longs ns (if (> (* (inc c) 11) (alength ns0))
                      (let [cap (quot (alength ns0) 11)
                            grown (Arrays/copyOf ns0 (* 11 (max (inc c) (* 2 cap) 32)))]
                        (set! nodes grown)
                        grown)
                      ns0)
          new-count (arena-push ns c parent kept
                                (rem span 4294967296)
                                (quot span 4294967296))]
      (set! count new-count)
      (dec new-count)))

  (unlink [this ^long node]
    (let [^longs ns nodes] (arena-unlink ns node))
    this)

  (insert-after [this ^long sibling ^long node]
    (let [^longs ns nodes] (arena-insert-after ns sibling node))
    this)

  (adopt [this ^long into ^long from ^long until]
    (let [^longs ns nodes] (arena-adopt ns into from until))
    this)

  (kind [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-kind))))

  (tag [this ^long id] (let [^longs ns nodes] (bit-and 0xff (aget ns (+ (* id stride) f-kind)))))

  (num [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-num))))

  (parent [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-parent))))

  (prev [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-prev))))

  (next [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-next))))

  (first [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-first))))

  (last [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-last))))

  (span-start [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-span-s))))

  (span-end [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-span-e))))

  (extra-start [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-extra-s))))

  (extra-end [this ^long id] (let [^longs ns nodes] (aget ns (+ (* id stride) f-extra-e))))

  (set-kind [this ^long id ^long kept] (let [^longs ns nodes] (aset ns (+ (* id stride) f-kind) kept)) this)

  (set-tag [this ^long id ^long tag]
    (let [^longs ns nodes
          at (+ (* id stride) f-kind)]
      (aset ns at (bit-or tag (bit-and 0xffffff00 (aget ns at)))))
    this)

  (set-num [this ^long id ^long n] (let [^longs ns nodes] (aset ns (+ (* id stride) f-num) n)) this)

  (set-span [this ^long id ^long start ^long end]
    (let [^longs ns nodes
          at (+ (* id stride) f-span-s)]
      (aset ns at start)
      (aset ns (inc at) end))
    this)

  (set-span-start [this ^long id ^long start]
    (let [^longs ns nodes] (aset ns (+ (* id stride) f-span-s) start)) this)

  (set-span-end [this ^long id ^long end]
    (let [^longs ns nodes] (aset ns (+ (* id stride) f-span-e) end)) this)

  (set-extra [this ^long id ^long start ^long end]
    (let [^longs ns nodes
          at (+ (* id stride) f-extra-s)]
      (aset ns at start)
      (aset ns (inc at) end))
    this)

  (set-parent [this ^long id ^long v] (let [^longs ns nodes] (aset ns (+ (* id stride) f-parent) v)) this)

  (set-prev [this ^long id ^long v] (let [^longs ns nodes] (aset ns (+ (* id stride) f-prev) v)) this)

  (set-next [this ^long id ^long v] (let [^longs ns nodes] (aset ns (+ (* id stride) f-next) v)) this)

  (set-first [this ^long id ^long v] (let [^longs ns nodes] (aset ns (+ (* id stride) f-first) v)) this)

  (set-last [this ^long id ^long v] (let [^longs ns nodes] (aset ns (+ (* id stride) f-last) v)) this)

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

  (write-own [this ^long start ^long end]
    (.append-from-within own start end)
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
  (long-array (* n stride)))

(defn document
  "An empty document over `text`, which is cut where the tree can keep a place,
  on a character's boundary. `config` is what the reader was configured with,
  kept so `jotdown.core/parse*` can read more text into the same document."
  ([^String text] (document text nil))
  ([^String text config]
   (let [cut (if (< (.length text) most) text (subs text 0 most))
         bytes (.getBytes cut)
         room (if (< (alength bytes) short-limit) inline block)
         n (+ (quot (alength bytes) room) 32)
         ^Document doc (Document. (arena n) 0 cut bytes
                                 (buffer (if (> (alength bytes) 4096)
                                           (min 8192 (quot (alength bytes) 8))
                                           0)) [] [] config)]
     ;; The root, whose children are the document's blocks.
     (.make doc (kind :document 0) 0 0)
     doc)))

;; ---- A node, as its reader walks it ---------------------------------------

(deftype Node [^Document doc ^long id]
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
