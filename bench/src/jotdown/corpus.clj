(ns jotdown.corpus
  "The texts the parse benchmark reads: replies written by a generator that
  gives the same ones on every run (a port of flowdown's `corpus.rs`), and the
  CommonMark specification."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private u64 (* 4294967296 4294967296))
(def ^:private half64 (* 4294967296 2147483648))

(defn- wrap64
  "`x` as a signed 64-bit long, wrapping as two's complement."
  ^long [x]
  (let [m (mod x u64)]
    (if (>= m half64) (- m u64) m)))

(defn- shift-right
  "Logical shift right of the 64-bit `s` by `n`."
  ^long [^long s ^long n]
  (unsigned-bit-shift-right s n))

(defn- below!
  "A number below `limit` from the generator in the atom `state` (xorshift64*)."
  [state ^long limit]
  (let [^long s @state
        s (bit-xor s (shift-right s 12))
        s (bit-xor s (bit-shift-left s 25))
        s (bit-xor s (shift-right s 27))
        _ (vreset! state s)
        prod (wrap64 (* s 0x2545f4914f6cdd1d))]
    (rem (shift-right prod 33) limit)))

(def ^:private words
  ["the" "parser" "reads" "each" "line" "once" "and" "keeps" "a" "tree" "of" "nodes"
   "for" "reply" "that" "model" "writes" "when" "request" "fails" "cache" "is"
   "cold" "we" "retry" "with" "backoff" "until" "deadline" "session" "holds" "its"
   "own" "lock" "so" "second" "writer" "refused" "tests" "cover" "edge" "cases"
   "in" "stream" "handler" "returns" "an" "error" "before" "any" "byte" "sent"
   "migration" "table" "index" "query" "\u043f\u043b\u0430\u043d\u0430"
   "\u043e\u0442\u0432\u0435\u0442" "\u0431\u044b\u0441\u0442\u0440\u043e"
   "naïve" "café"])

(def ^:private idents
  ["parse_as" "Document" "cargo test" "--schema" "src/lib.rs" "Vec<u32>" "retry()"
   "LLX_RECORD" "apply_patch" "git status" "node.kind()" "0.5.1"])

(def ^:private langs ["rust" "sh" "ts" "json" "python" "diff" ""])

(def ^:private code
  ["let doc = flowdown::parse(text);"
   "for block in doc.blocks() {"
   "    println!(\"{:?}\", block.kind());"
   "}"
   "cargo test --workspace -- --nocapture"
   "export const run = async (id: string) => await fetch(`/api/${id}`)"
   "if (!res.ok) throw new Error(`status ${res.status}`)"
   "{ \"name\": \"llx\", \"version\": \"0.5.1\", \"private\": true }"
   "def retry(times: int = 3) -> None:"
   "    return [x * 2 for x in range(times) if x % 2 == 0]"
   "-    let old = *a < b && c > d;"
   "+    let new = a[0] * b[1] + c_d_e;"
   "# a comment with `ticks`, *stars* and [brackets](not-a-link)"])

(def ^:private callouts ["NOTE" "TIP" "IMPORTANT" "WARNING" "CAUTION"])

(defn- pick [state ^long n of]
  (nth of (below! state n)))

(defn- append-words! [state ^StringBuilder out ^long total]
  (dotimes [index total]
    (when (pos? index) (.append out \space))
    (let [word (pick state (count words) words)
          word (str word)]
      (case (below! state 28)
        0 (.append out (str "**" word "**"))
        1 (.append out (str "*" word "*"))
        (2 3) (.append out (str "`" (pick state (count idents) idents) "`"))
        4 (.append out (str "[" word "](https://example.com/docs/" word "?v=2)"))
        5 (.append out (str "~~" word "~~"))
        6 (.append out (str word "_" word))
        7 (.append out (str "https://example.com/" word))
        8 (.append out (str word " &amp; " word))
        (.append out word)))))

(defn- append-sentence! [state ^StringBuilder out]
  (append-words! state out (+ 6 (below! state 14)))
  (.append out \.))

(defn- append-paragraph! [state ^StringBuilder out]
  (dotimes [index (+ 1 (below! state 4))]
    (.append out (cond (zero? index) ""
                       (even? index) "\n"
                       :else " "))
    (append-sentence! state out))
  (.append out "\n\n"))

(defn- append-list! [state ^StringBuilder out ordered? ^String prefix]
  (dotimes [index (+ 3 (below! state 4))]
    (let [task (and (not ordered?) (zero? (below! state 6)))]
      (if ordered?
        (.append out (str prefix (inc index) ". "))
        (.append out (str prefix "- " (if task "[x] " "")))))
    (append-words! state out (+ 3 (below! state 9)))
    (.append out \newline)
    (when (zero? (below! state 5))
      (.append out (str prefix "   - "))
      (append-words! state out 4)
      (.append out (str "\n" prefix "   - "))
      (append-words! state out 5)
      (.append out \newline)))
  (.append out \newline))

(defn- append-code! [state ^StringBuilder out ^String prefix]
  (.append out (str prefix "```" (pick state (count langs) langs) "\n"))
  (dotimes [_ (+ 3 (below! state 10))]
    (.append out (str prefix (pick state (count code) code) "\n")))
  (.append out (str prefix "```\n\n")))

(defn- append-table! [state ^StringBuilder out]
  (let [columns (+ 2 (below! state 3))]
    (dotimes [row (+ 4 (below! state 5))]
      (.append out \|)
      (dotimes [column columns]
        (if (= row 1)
          (.append out (nth [" --- |" " :-: |" " ---: |"] (mod column 3)))
          (do (.append out \space)
              (append-words! state out (+ 1 (below! state 3)))
              (.append out " |"))))
      (.append out \newline))
    (.append out \newline)))

(defn- append-quote! [state ^StringBuilder out]
  (dotimes [_ (+ 1 (below! state 3))]
    (.append out "> ")
    (append-sentence! state out)
    (.append out \newline))
  (.append out \newline))

(defn- append-form! [state ^StringBuilder out]
  (case (below! state 8)
    (0 1) (do (.append out (str "> [!" (pick state (count callouts) callouts) "]\n"))
              (append-quote! state out))
    2 (do (.append out "> [!STEPS] ")
          (append-words! state out 3)
          (.append out \newline)
          (dotimes [step (+ 3 (below! state 3))]
            (.append out (str (inc step) ". **" (pick state (count words) words) "**\n   "))
            (append-sentence! state out)
            (.append out \newline)
            (when (zero? (below! state 2))
              (.append out \newline)
              (append-code! state out "   ")))
          (.append out \newline))
    3 (do (.append out "> [!TABS]\n")
          (doseq [tab ["macOS" "Linux" "Docker"]]
            (.append out (str "#### " tab "\n\n"))
            (append-code! state out "")
            (append-paragraph! state out))
          (.append out "---\n\n"))
    4 (do (.append out "> [!STATS]\n")
          (doseq [figure ["3.1x" "42 ms" "0"]]
            (.append out (str "- **" figure "** "))
            (append-words! state out 3)
            (.append out \newline))
          (.append out \newline))
    5 (doseq [kind ["PROS" "CONS"]]
        (.append out (str "> [!" kind "]\n"))
        (append-list! state out false ""))
    6 (do (.append out "> [!DETAILS] ")
          (append-words! state out 3)
          (.append out \newline)
          (append-quote! state out))
    (do (.append out "> [!SOURCES]\n")
        (dotimes [source 3]
          (.append out "- [")
          (.append out (str (pick state (count words) words)))
          (.append out (str "](https://example.com/s/" source ") - "))
          (append-words! state out 4)
          (.append out \newline))
        (.append out \newline))))

(defn- append-block! [state ^StringBuilder out forms?]
  (case (below! state (if forms? 24 20))
    (0 1 2 3 4 5 6 7) (append-paragraph! state out)
    (8 9) (do (.append out (nth ["## " "### " "#### "] (below! state 3)))
              (append-words! state out 3)
              (.append out "\n\n"))
    (10 11 12) (append-list! state out false "")
    13 (append-list! state out true "")
    (14 15 16) (append-code! state out "")
    17 (append-table! state out)
    18 (append-quote! state out)
    19 (.append out "---\n\n")
    (append-form! state out)))

(defn reply
  "A reply of at least `bytes` bytes, made of `forms?` (else GitHub's Markdown
  only), the same for the same `seed`."
  [^long seed ^long bytes forms?]
  (let [state (volatile! seed)
        out (StringBuilder.)]
    (while (< (.length out) bytes)
      (append-block! state out forms?))
    (.toString out)))

(defn- spec-text []
  (slurp (io/resource "jotdown/spec/commonmark/spec.txt")))

(def reply-specs
  "The generated texts: name -> `[what seed bytes forms?]`."
  {"reply, 1 KB" ["a short answer" 11 1024 true]
   "reply, 8 KB" ["an answer with its forms" 12 8192 true]
   "reply, 64 KB" ["a long report" 13 65536 true]
   "reply, 512 KB" ["far past what a model writes" 14 524288 true]
   "github, 64 KB" ["the same, GitHub's Markdown only" 15 65536 false]})

(defn text-by-name
  "The text `name`, or nil."
  [name]
  (if-let [[_ seed bytes forms?] (reply-specs name)]
    (reply seed bytes forms?)
    (when (= name "spec.txt") (spec-text))))

(defn texts
  "Every text the parse benchmark reads, `[name what text]`."
  []
  (into [["spec.txt" "the CommonMark specification" (spec-text)]]
        (map (fn [[name [what seed bytes forms?]]]
               [name what (reply seed bytes forms?)]))
        reply-specs))
