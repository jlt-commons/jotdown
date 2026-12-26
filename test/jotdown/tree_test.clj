(ns jotdown.tree-test
  "Any text is a document: nothing throws, and every node's text is a cut that
  exists."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [html outline]]
            [jotdown.testing.spec :as spec]))

(defn- next-random
  "The generator's next state: xorshift64, as flowdown's tests seed it."
  ^long [^long s]
  (let [s (bit-xor s (bit-shift-left s 13))
        s (bit-xor s (unsigned-bit-shift-right s 7))]
    (bit-xor s (bit-shift-left s 17))))

(defn- below
  "A number below `limit` from state `s`, and the state after it."
  [^long s ^long limit]
  (let [s (next-random s)]
    [(mod s limit) s]))

(defn- join-n [s n] (str/join (repeat n s)))

;; What a parser trips on, to be put together at random.
(def pieces
  ["*" "**" "_" "__" "~" "`" "``" "```" "~~~" "$" "$$" "$x$" "$5" "[^1]" "[^1]: "
   "```math" "[" "]" "![" "(" ")" "<" ">" "&" "&amp;" "&#35;" "&#x;" "\\" "\n" "\n\n"
   "\r\n" "\r" "\t" " " "  " "    " "> " ">" "- " "* " "+ " "1. " "2) " "10. " "# "
   "## " "---" "===" "***" "|" "| a | b |" "|---|:-:|" "\\|" "[!NOTE]" "[!STEPS]"
   "[!TABS]" "[!DETAILS] t" "[x] " "[ ] " "<div>" "</div>" "<!--" "-->" "<?" "?>"
   "<![CDATA[" "]]>" "<a href='x'>" "<script>" "</pre>" "[a]: /b 'c'" "[a]" "[a][]"
   "](" "(\"/u \"t\")" "http://a.b/c?d=e&f;" "www.a.b" "ftp://x.y" "<http://a>" "<a@b.c>"
   "a" "word " "\u00e9" "\u044f" (str (char 0x1f600)) "\u00a0" "\u0000" "\u2028"])

(defn- read-all
  "Every dialect reads `text`, prints it, and keeps it: nothing fails."
  [^String text]
  (doseq [dialect [:commonmark :github :reply]]
    (let [doc (fd/parse-as text dialect)]
      (html doc)
      (outline doc))))

(deftest pieces-put-together-at-random-are-read
  (loop [i 0 s -7046029254386353131]
    (when (< i 6000)
      (let [[n s] (below s 24)
            [text s] (loop [j 0 text (StringBuilder.) s s]
                       (if (< j n)
                         (let [[pick s] (below s (count pieces))]
                           (recur (inc j) (.append text (nth pieces pick)) s))
                         [(str text) s]))]
        (read-all text)
        (recur (inc i) s)))))

;; Lines a reply's forms are made of, to be put one under another at random: what
;; a marker takes is decided by the lines after it, and by the forms it stands in.
(def lines
  ["> [!TABS]" "> [!TABS] Title" "> [!STEPS]" "> [!STATS]" "> [!PROS]" "> [!CONS]"
   "> [!DETAILS] Title" "> [!SOURCES]" "> [!NOTE]" "> > [!TABS]" "- > [!TABS]"
   "  > [!TABS]" "## A" "### B" "#### C" "  #### D" "> ## E" "> #### F" "> > ### G"
   "- item" "1. **step**" "> - item" "---" "> ---" "words" "> words" "```" "[^1]: note"
   "[^1]" "" "" ">"])

(deftest forms-put-together-at-random-are-read
  (loop [i 0 s 0x2545f4914f6cdd1d]
    (when (< i 20000)
      (let [[n s] (below s 14)
            [text s] (loop [j 0 picked [] s s]
                       (if (< j (+ n 2))
                         (let [[pick s] (below s (count lines))]
                           (recur (inc j) (conj picked (nth lines pick)) s))
                         [(str/join "\n" picked) s]))]
        (read-all text)
        (recur (inc i) s)))))

(deftest every-example-cut-anywhere-is-read
  (doseq [example (mapcat #(spec/examples %1 %2)
                          [spec/commonmark spec/github spec/forms]
                          [false true false])
          :let [^String text (:markdown example)]
          cut (range (inc (.length text)))]
    (read-all (subs text 0 cut))))

(deftest a-reply-cut-mid-stream-reads-as-far-as-it-goes
  (let [reply (str "Intro **bold** text.\n\n> [!STEPS] Plan\n1. **One**\n   ```sh\n   run\n"
                   "   ```\n2. **Two**\n\n> [!TABS]\n#### A\n| a | b |\n|---|---|\n| 1 | 2 |\n"
                   "#### B\n- [x] done [link](https://a.b \"t\")\n")]
    (doseq [cut (range (inc (.length reply)))]
      (read-all (subs reply 0 cut)))))

(deftest deep-and-long-runs-are-read-in-time
  (let [cases [(join-n "[" 50000)
               (join-n "*a " 30000)
               (join-n "**a" 30000)
               (join-n "`a" 50000)
               (join-n "<" 50000)
               (join-n "> " 5000)
               (join-n "- " 2000)
               (join-n "[a](" 20000)
               (join-n "![[]()" 10000)
               (join-n "&" 50000)
               (join-n "\\" 50001)
               (join-n "_a_ *b* " 20000)
               (str (join-n "[" 10000) "a" (join-n "]" 10000))
               (str (join-n "*" 20000) "a" (join-n "*" 20000))
               (str (join-n "|a" 5000) "\n" (join-n "|-" 5000) "\n" (join-n "|b" 5000))
               (join-n "<!--" 20000)
               (join-n "http://a.b/" 10000)
               (join-n (str "http://" (char 0x3002)) 10000)
               ;; An address's trailing `)`s, each weighed against the brackets it holds.
               (str "https://a" (join-n ")" 100000))
               (str "https://a(" (join-n ")" 100000))
               (str (join-n "a " 20000) "\n" (join-n "[a]: b\n" 5000))
               (join-n "$a " 30000)
               (join-n "$$a" 30000)
               (join-n "$$\n" 20000)
               (str (join-n "[^a]" 20000) "\n\n" (join-n "[^a]: [^b]\n" 5000))
               (str (join-n "[^" 50000) "\n\n[^1]: a")
               (join-n "[^1]: " 20000)]
        started (System/nanoTime)]
    (doseq [^String case cases]
      (let [doc (fd/parse-as case :reply)]
        (is (or (some? (first (fd/blocks doc))) (.startsWith case "[")))))
    ;; Seconds would mean a quadratic walk; a debug build reads all of these in a fraction of one.
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 20000)
        (str (/ (- (System/nanoTime) started) 1000000.0) " ms"))))

(defn- count-nodes [node]
  (reduce (fn [n child] (+ n (count-nodes child))) 1 (fd/children node)))

(deftest rows-short-of-a-wide-table-are-filled-only-while-the-text-is-longer
  (let [filled (outline (fd/parse-as "| a | b | c |\n|---|---|---|\n| 1 |\n" :github))]
    (is (= 6 (count (re-seq #"cell\(none\)" filled)) filled))
    (let [wide (str (join-n "|x" 500) "\n" (join-n "|-" 500) "\n" (join-n "|x\n" 500))
          doc (fd/parse-as wide :github)
          n (count-nodes (fd/root doc))]
      (is (< n (* 3 (alength (.getBytes wide)))) (str n)))))

(deftest an-address-nests-brackets-32-deep-and-a-code-span-takes-79-backticks
  (let [link (fn [depth] (str "[a](" (join-n "(" depth) "b" (join-n ")" depth) ")"))]
    (is (.startsWith ^String (outline (fd/parse-as (link 32) :commonmark)) "p(a["))
    (is (.startsWith ^String (outline (fd/parse-as (link 33) :commonmark)) "p(\"[a]("))
    (let [code (fn [run] (let [ticks (join-n "`" run)] (str ticks " a " ticks)))]
      (is (= "p(code\"a\")" (outline (fd/parse-as (code 79) :commonmark))))
      (is (.startsWith ^String (outline (fd/parse-as (code 80) :commonmark)) "p(\"`")))))

(deftest a-backtick-run-closes-at-the-next-run-of-its-length-whatever-was-tried-before
  ;; The first run finds no closer and reads to the end; the later ones still find theirs.
  (is (= "p(\"``` a \" code\"b ` c ` d\" \" e\")"
         (outline (fd/parse-as "``` a `` b ` c ` d `` e" :commonmark))))
  (is (= "p(\"```` a \" code\"b `` c\" \" d\")"
         (outline (fd/parse-as "```` a ` b `` c ` d" :commonmark)))))

(deftest a-wide-table-takes-room-for-what-its-text-holds
  ;; A row's cells are made before their text is read. Reckoned from them, the first
  ;; cell, one byte in, made the rest of the document thousands of nodes a byte:
  ;; 500 columns over 20 KB asked room for millions, and the table of `bench/`'s
  ;; worst texts at 112 KB for 69 GB.
  (let [text (str (join-n "|x" 500) "\n" (join-n "|-" 500) "\n\n" (join-n "Some words of prose. " 1000))
        doc (fd/parse-as text :github)]
    (is (< (fd/node-capacity doc) (* 4 (alength (.getBytes text))))
        (str "room for " (fd/node-capacity doc) " nodes from " (alength (.getBytes text)) " bytes")))
  (let [n (quot 320000 20)
        worst (str (join-n "|x" n) "\n" (join-n "|-" n) "\n" (join-n "|x\n" n))
        doc (fd/parse-as worst :github)]
    (is (< (fd/node-capacity doc) (* 4 (alength (.getBytes worst)))))))
