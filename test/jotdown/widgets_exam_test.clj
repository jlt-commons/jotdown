(ns jotdown.widgets-exam-test
  "Exam: Generative Markdown is read as the npm package does. Every widget case
  of the forms spec (`example widgets`) is read with `parse-widgets` and printed
  as the file prints it, and any text stays a document read in time that grows
  with it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [kind-debug]]
            [jotdown.testing.spec :as spec]))

(def ^:private fence "````````````````````````````````")

(def blocks
  "flowdown's primitives that open a block, and the page's own `case`."
  ["state" "let" "card" "row" "col" "grid" "grid-item" "divider" "title" "caption"
   "metric" "progress" "chart" "slider" "input" "switch" "button" "pressable" "form"
   "textarea" "radio-group" "radio" "checkbox" "case"])

(def inlines
  "The components inside a line: flowdown's `badge` and the page's own `word`."
  ["badge" "word"])

(def catalog
  {:blocks blocks :inlines inlines :colors true})

(defn- cases
  "The widget cases: their number in the file, and the text with what it prints."
  []
  (let [lines (str/split-lines spec/forms)
        n (count lines)
        untabs #(str/replace % "\u2192" "\t")]
    (loop [i 0 number 0 found []]
      (if (>= i n)
        found
        (let [line (nth lines i)
              trimmed (str/trimr line)]
          (if-let [tag (and (.startsWith trimmed fence) (subs trimmed (count fence)))]
            (if-let [tag (and (.startsWith tag " example") (str/trim (subs tag (count " example"))))]
              (let [[markdown j] (loop [j (inc i) out []]
                                   (if (and (< j n) (not= "." (str/trimr (nth lines j))))
                                     (recur (inc j) (conj out (str (untabs (nth lines j)) "\n")))
                                     [(str/join out) j]))
                    [printed k] (loop [k (inc j) out []]
                                  (if (and (< k n) (not= fence (str/trimr (nth lines k))))
                                    (recur (inc k) (conj out (str (untabs (nth lines k)) "\n")))
                                    [(str/join out) k]))
                    number (inc number)]
                (recur k number (if (= "widgets" tag) (conj found [number markdown printed]) found)))
              (recur (inc i) number found))
            (recur (inc i) number found)))))))

(defn- quoted
  "`text` as JSON quotes it."
  [^String text ^StringBuilder out]
  (.append out \")
  (dotimes [i (.length text)]
    (let [c (.charAt text i)
          code (int c)]
      (case c
        \" (.append out "\\\"")
        \\ (.append out "\\\\")
        \newline (.append out "\\n")
        \return (.append out "\\r")
        \tab (.append out "\\t")
        \u0008 (.append out "\\b")
        \u000c (.append out "\\f")
        (if (< code 0x20)
          (.append out (format "\\u%04x" code))
          (.append out c)))))
  (.append out \"))

(defn- json-str
  [^String text]
  (let [out (StringBuilder.)]
    (quoted text out)
    (.toString out)))

(defn- component
  [node ^StringBuilder out]
  (.append out (str "component " (fd/name node)))
  (doseq [[key value] (fd/attributes node)]
    (.append out " ")
    (if (= value :flag)
      (.append out ^String key)
      (case (first value)
        :text (do (.append out (str key "=")) (quoted (second value) out))
        :word (.append out (str key "=" (second value)))
        :expr (.append out (str key "={" (second value) "}"))))))

(defn- head
  "The node's own line."
  [node ^StringBuilder out]
  (let [kind (fd/kind node)]
    (case kind
      :paragraph (.append out "paragraph")
      :heading (.append out (str "heading " (fd/heading-level node)))
      :list (.append out (if (fd/list-ordered? node) "list ordered" "list"))
      :item (.append out "item")
      :quote (.append out "quote")
      :code-block (.append out "code block")
      (:html-block :html) (do (.append out "html ")
                              (quoted (str/trimr (fd/text node)) out))
      :rule (.append out "rule")
      :hard-break (.append out "break")
      :strong (.append out "strong")
      :emphasis (.append out "emphasis")
      :code (do (.append out "code ") (quoted (fd/text node) out))
      :link (do (.append out "link ") (quoted (fd/dest node) out))
      :component (component node out)
      :logic (.append out (str (fd/name node) " " (fd/text node)))
      :value (.append out (str "value {" (fd/text node) "}"))
      :color (let [hue (fd/name node)]
               (if (str/blank? hue)
                 (.append out "mark")
                 (.append out (str "color " hue (when (fd/color-mark? node) " mark")))))
      (.append out (kind-debug node)))))

(declare walk)

(defn- line [depth text ^StringBuilder out]
  (dotimes [_ depth] (.append out "  "))
  (.append out ^String text)
  (.append out \newline))

(defn- walk
  [nodes depth ^StringBuilder out]
  (let [text (StringBuilder.)]
    (letfn [(flush []
              (when (pos? (.length text))
                (line depth (str "text " (json-str (.toString text))) out)
                (.setLength text 0)))]
      (doseq [node nodes]
        (let [kind (fd/kind node)]
          (cond
            (= :text kind) (.append text ^String (fd/text node))
            (= :soft-break kind) (.append text \newline)
            :else (do (flush)
                      (let [own (StringBuilder.)]
                        (head node own)
                        (line depth (.toString own) out))
                      (if (= :logic kind)
                        (let [[then other] (fd/children node)]
                          (line (inc depth) "then" out)
                          (when then (walk (fd/children then) (+ depth 2) out))
                          (when (and other (some? (fd/first-child other)))
                            (line (inc depth) "else" out)
                            (walk (fd/children other) (+ depth 2) out)))
                        (when-not (#{:code-block :code :html :html-block} kind)
                          (walk (fd/children node) (inc depth) out)))))))
      (flush))))

(defn outline
  [doc]
  (let [out (StringBuilder.)]
    (walk (fd/blocks doc) 0 out)
    (if (zero? (.length out)) "(empty)\n" (.toString out))))

(deftest spec-cases-read-as-the-file-prints-them
  (let [cases (cases)]
    (is (>= (count cases) 38) (str "found " (count cases) " widget cases"))
    (let [failed (into []
                       (keep (fn [[number markdown printed]]
                               (let [read (outline (fd/parse-widgets markdown catalog))]
                                 (when (not= read printed)
                                   (str "#" number "\n" markdown "--- expected\n" printed "--- read\n" read)))))
                       cases)]
      (is (empty? failed) (str/join "\n" failed)))))

(defn- next-random ^long [^long s]
  (let [s (bit-xor s (bit-shift-left s 13))
        s (bit-xor s (unsigned-bit-shift-right s 7))]
    (bit-xor s (bit-shift-left s 17))))

(def pieces
  ["<card>" "</card>" "<card title=\"a\" " "<slider bind=\"x\" min=1 />"
   "<button onpress={set(n, n + 1)}>" "</button>" "<row>" "</row>" "<badge>" "</badge>"
   "{#each xs as x, i}" "{#if a > b}" "{:else}" "{/each}" "{/if}" "{x.y}" "{" "}"
   "[word]{.blue}" "[w]{." "]{" "\n" "\n\n" "    " "text " "**b** " "```\n" "<div>"
   "\"" "'" "=" "\u03c4\u03bf\u03bd" (str (char 0x1f600)) "> " "- "])

(deftest any-text-is-a-document
  (let [started (System/nanoTime)
        failed (loop [i 0 s -7046029254386353131 failed []]
                 (if (>= i 3000)
                   failed
                   (let [[n s] (let [s (next-random s)] [(mod s 60) s])
                         [text s] (loop [j 0 text (StringBuilder.) s s]
                                    (if (< j n)
                                      (let [s (next-random s)]
                                        (recur (inc j) (.append text (nth pieces (mod s (count pieces)))) s))
                                      [(.toString text) s]))]
                     (outline (fd/parse-widgets text catalog))
                     ;; Every seventh character boundary, as a stream cuts it.
                     (let [bad (into []
                                     (remove nil?)
                                     (map-indexed (fn [at _]
                                                    (when (zero? (mod at 7))
                                                      (try (outline (fd/parse-widgets (subs text 0 at) catalog))
                                                           nil
                                                           (catch Throwable t (str "at " at ": " (.getMessage t))))))
                                                  text))]
                       (recur (inc i) s (into failed bad))))))]
    (is (empty? failed) (pr-str (vec (take 5 failed))))
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 60000)
        (str "took " (/ (- (System/nanoTime) started) 1000000.0) " ms"))))

(deftest deep-nesting-is-bounded
  (doseq [text [(apply str (repeat 20000 "<card>\n"))
                (apply str (repeat 20000 "{#if a}\n"))
                (apply str (repeat 10000 "<row><card>"))
                (str (apply str (repeat 10000 "<badge>")) (apply str (repeat 10000 "</badge>")))]
          :let [started (System/nanoTime)]]
    (outline (fd/parse-widgets text catalog))
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 10000)
        (str (alength (.getBytes text)) " bytes took " (/ (- (System/nanoTime) started) 1000000.0) " ms"))))

(def unit
  (str "## Lesson\n\nThe article [ton]{.blue} and [o]{.green .mark}.\n\n"
       "<state flow={10} />\n<card title=\"Water\">\n<slider bind=\"flow\" min=2 max=20 />\n"
       "<metric label=\"Cost\" value={flow * 2} />\n{#each [1, 2, 3] as x, i}\n- Item {x}\n{/each}\n"
       "{#if flow > 5}\nToo much.\n{:else}\nFine.\n{/if}\n"
       "<row><button onpress={set(flow, flow + 1)}>More</button><button>Less</button></row>\n</card>\n\n"
       "A paragraph with <badge color=green>A2</badge> and **bold**.\n\n"))

(defn- timed
  "How long reading `text` takes, the median of five."
  [text]
  (let [times (sort (repeatedly 5 (fn []
                                    (let [started (System/nanoTime)
                                          doc (fd/parse-widgets text catalog)]
                                      (is (some? (first (fd/blocks doc))))
                                      (- (System/nanoTime) started)))))]
    (nth times 2)))

(deftest time-grows-with-the-text
  (let [repeat-to (fn [n] (apply str (repeat (quot n (alength (.getBytes unit))) unit)))
        small (repeat-to 50000)
        large (repeat-to 200000)
        a (timed small)
        b (timed large)
        ratio (/ (double b) (max 1e-6 (double a)))]
    (is (<= ratio 6.0)
        (format "4x the text took %.1fx the time (%d -> %d ns)" ratio a b))))

(deftest colours-are-read-only-when-asked
  (let [off {:blocks blocks :inlines inlines :colors false}
        read (outline (fd/parse-widgets "A [word]{.blue} here.\n" off))]
    (is (= "paragraph\n  text \"A [word]{.blue} here.\"\n" read))))

(deftest only-the-names-given-are-components
  (let [few {:blocks ["card"] :inlines [] :colors true}
        read (outline (fd/parse-widgets "<card>\nIn.\n</card>\n\n<slider bind=\"x\" />\n\nA <badge>b</badge>.\n" few))
        expected (str "component card\n  paragraph\n    text \"In.\"\n"
                      "html \"<slider bind=\\\"x\\\" />\"\nparagraph\n  text \"A \"\n  html \"<badge>\"\n"
                      "  text \"b\"\n  html \"</badge>\"\n  text \".\"\n")]
    (is (= expected read))))

(deftest a-reply-without-widgets-reads-as-parse-does
  (let [text (str "# Title\n\nSome **text** with <span>html</span> and {braces}.\n\n- a\n- b\n\n"
                  "<div>\nblock\n</div>\n")
        plain (outline (fd/parse text))
        widgets (outline (fd/parse-widgets text catalog))]
    (is (= plain widgets) (str "parse:\n" plain "parse-widgets:\n" widgets))))
