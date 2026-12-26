(ns jotdown.widgets
  "Generative Markdown: a reply that lays out components written as tags
  (`<card>…</card>`), shows values (`{expression}`), repeats and chooses parts
  (`{#each …}`, `{#if …}`) and colours words (`[words]{.blue}`). The block pass
  keeps a component or a block of logic whole, as it keeps a block of HTML
  (`tags.clj` says how far one reaches); each is then read by a parse of its own
  (`expand`) and its nodes moved into the document (`graft`)."
  (:require [clojure.string :as str]
            [jotdown.blocks :as blocks]
            [jotdown.inline :as inline]
            [jotdown.notes :as notes]
            [jotdown.refs :as refs]
            [jotdown.scan :as scan]
            [jotdown.tree :as tree]
            [jotdown.widgets.tags :as tags])
  (:import [java.util Arrays]))

(def deepest
  "Components inside components, each read by a parse of its own: deeper than
  this is text."
  32)

(def ^:private t-component (tree/kind-tags :component))
(def ^:private t-logic (tree/kind-tags :logic))
(def ^:private t-table (tree/kind-tags :table))
(def ^:private t-link (tree/kind-tags :link))
(def ^:private t-image (tree/kind-tags :image))
(def ^:private t-paragraph (tree/kind-tags :paragraph))
(def ^:private t-branch (tree/kind-tags :branch))
(def ^:private t-text (tree/kind-tags :text))
(def ^:private t-html-block (tree/kind-tags :html-block))

(declare level blocks-of nested logic component component-or-logic block graft put!)

;; ---- A component's attributes ------------------------------------------------

(defn- attribute-key-end
  "Where the key from `i` ends: a letter or `_`, then letters, digits, `_`, `-`."
  [^String text i]
  (let [n (.length text)]
    (loop [j i]
      (if (< j n)
        (let [c (int (.charAt text j))]
          (if (or (<= 65 c 90) (<= 97 c 122) (== c 95)
                  (and (> j i) (or (<= 48 c 57) (== c 45))))
            (recur (inc j))
            j))
        j))))

(defn- closing-brace-str
  "Where the `{` at `open` closes, strings skipped."
  [^String text open]
  (let [n (.length text)]
    (loop [at open depth 0]
      (if (< at n)
        (let [c (.charAt text at)]
          (cond
            (or (= c \") (= c \') (= c \`))
            (let [close (loop [j (inc at)]
                          (if (and (< j n) (not= (.charAt text j) c)) (recur (inc j)) j))]
              (when (< close n) (recur (inc close) depth)))
            (= c \{) (recur (inc at) (inc depth))
            (= c \}) (let [depth (max 0 (dec depth))]
                       (if (zero? depth) at (recur (inc at) depth)))
            :else (recur (inc at) depth)))
        nil))))

(defn- assignment-str
  "A tag read as an assignment, `<let name = expression />`: where it ends and,
  once its `/>` came, its name and expression. On a String."
  [^String text]
  (let [n (.length text)
        blanks (fn [at] (loop [i at] (if (and (< i n) (or (= \space (.charAt text i)) (= \tab (.charAt text i)))) (recur (inc i)) i)))
        tag (blanks 0)
        first (blanks (+ tag 4))
        word (fn [c] (or (scan/is-ascii-alphanumeric c) (= c \_) (= c \$)))
        last (loop [i first] (if (and (< i n) (word (int (.charAt text i)))) (recur (inc i)) i))
        equals (blanks last)
        value (blanks (inc equals))
        named (and (> last first) (> first (+ tag 4)) (not (scan/is-ascii-digit (int (.charAt text first)))))
        taught (and (== value (inc last)) (< value n) (= \{ (.charAt text value)))]
    (when (and (.startsWith text "<let" tag)
               (< equals n) (= \= (.charAt text equals))
               named (not taught))
      (let [line (loop [i value] (if (and (< i n) (not= (.charAt text i) \newline)) (recur (inc i)) i))
            stop line]
        (loop [at value]
          (if (< at stop)
            (let [c (.charAt text at)]
              (cond
                (contains? #{\" \' \`} c)
                (let [close (loop [j (inc at)] (if (and (< j stop) (not= (.charAt text j) c)) (recur (inc j)) j))]
                  (when (< close stop) (recur (inc close))))
                (and (= c \/) (< (inc at) stop) (= \> (.charAt text (inc at))))
                (let [expr-start (loop [i value] (if (and (< i at) (scan/is-blank (int (.charAt text i)))) (recur (inc i)) i))
                      expr-end (loop [i at] (if (and (> i expr-start) (scan/is-blank (int (.charAt text (dec i))))) (recur (dec i)) i))
                      expr (subs text expr-start expr-end)
                      braced (and (pos? (.length expr)) (= \{ (.charAt expr 0))
                                   (some? (closing-brace-str expr 0))
                                   (= (closing-brace-str expr 0) (dec (.length expr))))
                      expr (if braced
                             (let [^String inner (subs expr 1 (dec (.length expr)))]
                               (let [s (loop [s 0] (if (and (< s (.length inner)) (scan/is-blank (int (.charAt inner s)))) (recur (inc s)) s))
                                     e (loop [e (.length inner)] (if (and (> e s) (scan/is-blank (int (.charAt inner (dec e))))) (recur (dec e)) e))]
                                 (subs inner s e)))
                             expr)]
                  [(+ at 2) [(subs text first last) expr]])
                :else (recur (inc at))))
            [stop nil]))))))

(defn- attribute-value
  "The value after `=` in `text` at `at`: `[value rest-at]`."
  [^String text ^long at]
  (let [n (.length text)]
    (when (< at n)
      (let [c (.charAt text at)]
        (cond
          (or (= c \") (= c \'))
          (let [close (.indexOf text (int c) (inc at))]
            (when (>= close 0)
              [[:text (subs text (inc at) close)] (inc close)]))

          (= c \{)
          (when-let [close (closing-brace-str text at)]
            [[:expr (subs text (inc at) close)] (inc close)])

          :else
          (let [end (loop [i at]
                      (if (and (< i n)
                               (let [ch (.charAt text i)]
                                 (not (or (scan/white-space? (char ch)) (= ch \/) (= ch \>)))))
                        (recur (inc i))
                        i))]
            (when (> end at)
              [[:word (subs text at end)] end])))))))

(defn attributes-of
  "The attributes of the opening tag `text` (`<name …>`), as the pairs
  `[key value]` in the order they are written; a key written twice is its first,
  as the npm package reads it. A value is `[:text \"…\"]`, `[:word \"…\"]`,
  `[:expr \"…\"]` or `:flag`."
  [^String text]
  (let [read (assignment-str text)
        assigned (when (and read (second read))
                   (let [[_ [name expr]] read]
                     [name [:expr expr]]))
        text (if assigned "" text)
        trimmed (str/triml text)
        body (if (.startsWith ^String trimmed "<") (subs trimmed 1) "")
        n (.length body)
        name-end (loop [i 0]
                   (if (and (< i n) (let [c (.charAt body i)]
                                      (not (or (Character/isWhitespace (char c)) (= c \/) (= c \>)))))
                     (recur (inc i))
                     i))
        rest (subs body (min name-end n))]
    (loop [rest rest seen #{} out (cond-> [] assigned (conj assigned))]
      (let [text (str/triml rest)]
        (if (empty? text)
          out
          (let [end (attribute-key-end text 0)
                key (when (pos? end) (subs text 0 end))
                ^String after (when key (subs text end))]
            (if (nil? key)
              out
              (let [[value after]
                    (if (and (.startsWith ^String after "="))
                      (if-let [[value rest-at] (attribute-value text (inc end))]
                        [value rest-at]
                        [::bad nil])
                      [:flag end])]
                (if (= value ::bad)
                  out
                  (if (contains? seen key)
                    (recur (subs text after) seen out)
                    (recur (subs text after) (conj seen key) (conj out [key value]))))))))))))

;; ---- Where what a parse of its own read is put --------------------------------

;; A place: `[:under id]` or `[:after id]`.
(defn- put!
  [^jotdown.tree.Document doc ^long node place]
  (if (= :under (first place))
    (do (.append doc (second place) node) place)
    (do (.insert-after doc (second place) node) [:after node])))

(defn- graft
  "The children of `from` in `sub`, moved into `doc` at `place`: every node of
  `sub` is copied after `doc`'s, its texts after `doc`'s own."
  [^jotdown.tree.Document doc ^jotdown.tree.Document sub ^long from place]
  (let [^bytes src (.source-bytes doc)
        offset (+ (alength src) (.own-length doc))
        ids (.node-count doc)
        titles-offset (count (.titles-vector doc))
        aligns-offset (count (.aligns-vector doc))
        sub-count (.node-count sub)
        ^bytes sub-src (.source-bytes sub)
        ^jotdown.tree.Buffer sub-own (.own-buffer sub)]
    (.room doc)
    ;; The sub-document's bytes become the document's own text.
    (.write-bytes doc sub-src 0 (alength sub-src))
    (let [own-bytes (.slice sub-own 0 (.length sub-own))]
      (.write-bytes doc own-bytes 0 (alength own-bytes)))
    (dotimes [i sub-count]
      (let [s (.span-start sub i)
            e (.span-end sub i)
            tag (.tag sub i)
            extra-s (.extra-start sub i)
            extra-e (.extra-end sub i)
            num (.num sub i)
            id (.make doc (.kind sub i) (+ s offset) (+ e offset))
            fixed-id (fn [x] (if (= x tree/none) tree/none (+ x ids)))]
        (.set-extra doc id (if (= tag t-table) extra-s (+ extra-s offset))
                    (if (= tag t-table) extra-e (+ extra-e offset)))
        (.set-num doc id (if (and (or (= tag t-link) (= tag t-image)) (pos? num))
                           (+ num titles-offset)
                           num))
        ;; Its relatives, as indices in the document.
        (.set-parent doc id (fixed-id (.parent sub i)))
        (.set-prev doc id (fixed-id (.prev sub i)))
        (.set-next doc id (fixed-id (.next sub i)))
        (.set-first doc id (fixed-id (.first sub i)))
        (.set-last doc id (fixed-id (.last sub i)))))
    (doseq [[s e] (.titles-vector sub)]
      (.push-title doc (+ s offset) (+ e offset)))
    (doseq [align (.aligns-vector sub)]
      (.push-align doc align))
    (loop [child (.first sub from)
           place place]
      (when (not= child tree/none)
        (let [next (.next sub child)]
          (recur next (put! doc (+ child ids) place)))))))

;; ---- A component or block of logic read ---------------------------------------

(defn- level
  "`text` read into blocks, its components and blocks of logic each by a parse of
  its own."
  [^String text scope ^long depth]
  (let [reads {:gfm true :forms true :math true
               :widgets (:catalog scope)
               :within (:within scope)}
        ^jotdown.tree.Document doc (tree/document text)
        ^jotdown.blocks.Blocks b (blocks/read doc reads)
        pending (loop [id 0 found []]
                  (if (< id (.node-count doc))
                    (let [tag (.tag doc id)]
                      (recur (inc id)
                             (if (or (= tag t-component) (= tag t-logic))
                               (conj found id)
                               found)))
                    found))]
    (inline/read doc (.definitions b) (.footnotes b) reads)
    (doseq [id pending]
      (block doc id scope depth))
    doc))

(defn- sub-bytes
  "`bytes` from `from` to `to`, or an empty array outside it."
  ^bytes [^bytes bytes ^long from ^long to]
  (if (and (<= 0 from) (<= from to) (<= to (alength bytes)))
    (Arrays/copyOfRange bytes from to)
    (byte-array 0)))

(defn- blocks-of
  "`text` (bytes) read as blocks, its first line left out when blank and its
  common indentation taken off."
  [^jotdown.tree.Document doc ^bytes text place scope ^long depth]
  (if (>= depth deepest)
    (let [^bytes src (.source-bytes doc)
          start (+ (alength src) (.own-length doc))
          n (alength text)]
      (.room doc)
      (.write-bytes doc text 0 n)
      (let [node (.make doc (tree/kind :text 0) start (+ start n))]
        (put! doc node place)))
    (let [n (alength text)
          first-end (let [i (scan/find-until text 0 n 10)] (if (< i 0) n i))
          blank (loop [i 0]
                  (cond
                    (>= i first-end) true
                    (let [c (aget text i)] (or (== c 32) (== c 9))) (recur (inc i))
                    :else false))
          text (if (and blank (< first-end n))
                 (sub-bytes text (inc first-end) n)
                 text)
          text (tags/dedent (String. text))
          sub (level text scope (inc depth))]
      (graft doc sub 0 place))))

(defn- nested
  "What a component or a branch holds: blocks, or the text of one line."
  [^jotdown.tree.Document doc ^bytes text place scope ^long depth]
  (if (>= (scan/find-until text 0 (alength text) 10) 0)
    (blocks-of doc text place scope depth)
    (let [line (str/trim (String. text))
          ^bytes line-bytes (.getBytes line)]
      (cond
        (some? (tags/opener line-bytes (get-in scope [:catalog :blocks])))
        (blocks-of doc (.getBytes (str line "\n")) place scope depth)

        (not (empty? line))
        (let [sub (tree/document line)
              paragraph (.push sub 0 (tree/kind :paragraph 0) (tree/pack-span 0 (alength line-bytes)))
              reads {:gfm true :forms true :math true
                     :widgets (:catalog scope)
                     :within (:within scope)}]
          (inline/read sub (refs/refs) (notes/notes) reads)
          (graft doc sub paragraph place))))))

(defn- part-of
  "`text` (bytes) from `from` to `to` but its last byte (the line's newline)."
  ^bytes [^bytes text ^long from ^long to]
  (let [to (max from (dec to))]
    (sub-bytes text from to)))

(defn- logic
  "A block of logic: its word and head kept on its node, its two branches under
  it."
  [^jotdown.tree.Document doc ^long id ^bytes text ^long base scope ^long depth]
  (let [n (alength text)
        first-end (let [i (scan/find-until text 0 n 10)] (if (< i 0) n i))
        [[word word-end] [head head-end]]
        (or (tags/logic-open text 0 first-end) [[0 0] [0 0]])
        body (inc first-end)
        ;; Where each line starts; the text's end counts as one more line's start.
        [other end]
        (loop [at body open 0 other nil end (inc n)]
          (if (>= at (inc n))
            [other end]
            (let [row-end (let [i (scan/find-until text at n 10)] (if (< i 0) n i))
                  [delta is-other] (tags/logic-line text at row-end)
                  other (if (and is-other (zero? open) (nil? other)) [at (inc row-end)] other)
                  open (+ open delta)]
              (if (neg? open)
                [other at]
                (recur (inc row-end) open other end)))))]
    (.set-extra doc id (+ base word) (+ base word-end))
    (.set-span doc id (+ base head) (+ base head-end))
    (let [scope {:catalog (:catalog scope) :within true}
          then (part-of text body (if other (first other) end))
          otherwise (if other (part-of text (second other) end) (byte-array 0))]
      (doseq [branch [then otherwise]]
        (let [node (.push doc id (tree/kind :branch 0) 0)]
          (blocks-of doc branch [:under node] scope depth))))))

(defn- component
  "One component: its node keeps its opening tag and its name, its children are
  what it holds."
  [^jotdown.tree.Document doc ^long id ^bytes text ^long base [name closed empty] scope ^long depth]
  (let [n (alength text)
        name-bytes (.getBytes ^String name)
        lt (let [i (scan/find-until text 0 n 60)] (if (< i 0) 0 i))
        assigned (when (and empty (= name "let")) (tags/assignment text 0))
        tag (if assigned
              (when (second assigned) [(first assigned) true])
              (tags/opening-tag text 0 n))]
    (if (nil? tag)
      (do (.set-kind doc id (tree/kind :html-block 0))
          (.set-span doc id (.span-start doc id) (.span-start doc id)))
      (let [[end alone] tag]
        (.set-span doc id (+ base lt) (+ base end))
        (.set-extra doc id (+ base lt 1) (+ base lt 1 (alength name-bytes)))
        (when-not (or alone empty)
          (let [closer (when closed
                         (loop [i (- n 2)]
                           (cond
                             (< i 0) nil
                             (and (== 60 (aget text i)) (== 47 (aget text (inc i)))
                                  (scan/starts-with? text (+ i 2) name-bytes)) i
                             :else (recur (dec i)))))
                close (or closer n)
                inner (sub-bytes text end (max end close))]
            (nested doc inner [:under id] {:catalog (:catalog scope) :within true} depth)))))))

(defn- component-or-logic
  "A component, and what stands beside it on the line where it closes: components
  side by side (`<button>7</button><button>8</button>`) are each their own."
  [^jotdown.tree.Document doc ^long id ^bytes bytes ^long base scope ^long depth]
  (let [trimmed-start (str/triml (String. bytes))
        name (tags/opener (.getBytes trimmed-start) (get-in scope [:catalog :blocks]))]
    (when name
      (let [n (alength bytes)
            ^jotdown.widgets.tags.Scan scan (tags/scan-of name)
            ;; Line by line, in bytes: where the outermost tag closes, and where the
            ;; line that holds it starts.
            [end at]
            (loop [line-start 0
                   line-end (let [i (scan/find-until bytes 0 n 10)] (if (< i 0) n i))]
              (let [close (when-not (tags/in-fence scan bytes line-start line-end)
                            (tags/line scan bytes line-start line-end))]
                (if close
                  [close line-start]
                  (if (>= line-end n)
                    [nil line-start]
                    (let [next-start (inc line-end)
                          next-end (let [i (scan/find-until bytes next-start n 10)] (if (< i 0) n i))]
                      (recur next-start next-end))))))
            ^String rest (when end
                           (let [r (String. ^bytes (sub-bytes bytes end n))]
                             (when-not (str/blank? r) r)))
            whole (if (and end rest) (sub-bytes bytes 0 end) bytes)]
        (component doc id whole base [name (zero? (.depth scan)) (tags/holds-nothing? scan)] scope depth)
        (when rest
          (nested doc (.getBytes ^String rest) [:after id] scope depth))))))

(defn- block
  "The component or block of logic `id`, read."
  [^jotdown.tree.Document doc ^long id scope ^long depth]
  (let [span-start (.span-start doc id)
        span-end (.span-end doc id)
        whole (.text doc span-start span-end)
        ^bytes whole-b (.getBytes whole)
        n (alength whole-b)
        text (sub-bytes whole-b 0 (if (and (pos? n) (== 10 (aget whole-b (dec n)))) (dec n) n))]
    (if (= t-logic (.tag doc id))
      (logic doc id text span-start scope depth)
      (component-or-logic doc id text span-start scope depth))))

(defn parse-widgets
  "`text` read as an agent's reply (as `parse` reads it), with the components
  `widgets` names, blocks of logic, values and, when asked, coloured words. Any
  text is a document."
  [^String text widgets]
  (level text {:catalog widgets :within false} 0))
