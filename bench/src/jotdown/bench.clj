(ns jotdown.bench
  "The parse benchmark: each text read whole, once, the median of `rounds`
  rounds; and the corpus hashes, to check the generator against flowdown's."
  (:import [jotdown.blocks Blocks]
           [jotdown.inline Inline Walk])
  (:require [clojure.string :as str]
            [jotdown.core :as fd]
            [jotdown.corpus :as corpus]
            [jotdown.scan :as scan]))

(defn- wrap64
  ^long [x]
  (let [u64 (* 4294967296 4294967296)
        m (mod x u64)]
    (if (>= m (* 4294967296 2147483648)) (- m u64) m)))

(defn- fnv
  "The fold the corpus check uses: `h * 1099511628211 + b`, wrapping."
  [^String text]
  (let [bs (.getBytes text)]
    (loop [i 0 h (wrap64 0)]
      (if (< i (alength bs))
        (recur (inc i) (wrap64 (+ (wrap64 (* h 1099511628211)) (bit-and 0xff (aget bs i)))))
        h))))

(defn- median [xs]
  (let [s (vec (sort xs))] (nth s (quot (count s) 2))))

(defn- time-parse
  "The median nanoseconds to parse `text` as a reply, `rounds` reads."
  [^String text rounds]
  (median (for [_ (range rounds)]
            (let [t0 (System/nanoTime)]
              (fd/parse text)
              (- (System/nanoTime) t0)))))

(defn- time-parse-walked
  "The same, with every node then visited and its text read."
  [^String text rounds]
  (median (for [_ (range rounds)]
            (let [t0 (System/nanoTime)]
              (let [doc (fd/parse text)]
                (letfn [(walk [n]
                          (fd/kind n) (fd/text n)
                          (doseq [c (fd/children n)] (walk c)))]
                  (walk (fd/root doc))))
              (- (System/nanoTime) t0)))))

(defn- format-size [n]
  (cond (>= n 1048576) (format "%.2f MB" (/ n 1048576.0))
        (>= n 1024) (format "%.1f KB" (/ n 1024.0))
        :else (str n " B")))

(defn- format-time [^long ns]
  (cond (>= ns 1000000) (format "%.2f ms" (/ ns 1e6))
        (>= ns 1000) (format "%.1f µs" (/ ns 1000.0))
        :else (format "%d ns" ns)))

(defn- run-bench [rounds]
  (let [texts (corpus/texts)
        rows (for [[name _ text] texts]
               (let [bytes (alength (.getBytes ^String text))]
                 [name bytes (time-parse text rounds) (time-parse-walked text rounds)]))]
    (println "| Text | Size | read | read, walked | MB/s |")
    (println "| --- | ---: | ---: | ---: | ---: |")
    (let [total-bytes (reduce + (map second rows))
          total-ns (reduce + (map #(nth % 2) rows))]
      (doseq [[name bytes ns walked] rows]
        (println (format "| %s | %s | %s | %s | %.1f |"
                         name (format-size bytes) (format-time ns) (format-time walked)
                         (* 1000.0 (/ bytes ns)))))
      (println)
      (println (format "whole corpus: %s in %s, %.1f MB/s"
                       (format-size total-bytes) (format-time total-ns)
                       (* 1000.0 (/ total-bytes total-ns)))))))

(defn- profile-corpus [name]
  (require '[jolt.profile :as prof])
  (let [text (or (corpus/text-by-name name)
                 (throw (ex-info "no such text" {:name name})))
        sample! (resolve 'jolt.profile/sample!)
        report (resolve 'jolt.profile/sample-report)]
    (sample! {:interval-ms 1})
    (dotimes [_ 300] (fd/parse text))
    ((resolve 'jolt.profile/stop-sampling!))
    (report {:limit 30})))

(defn unit-cases []
  [["plain" (apply str (repeat 2000 "hello world "))]
   ["strong" (apply str (repeat 1000 "**bold** "))]
   ["em" (apply str (repeat 1000 "*em* "))]
   ["strike" (apply str (repeat 1000 "~~strike~~ "))]
   ["underscore" (apply str (repeat 1000 "snake_case "))]
   ["code" (apply str (repeat 1000 "`ident` "))]
   ["link" (apply str (repeat 500 "[word](https://example.com/docs/word?v=2) "))]
   ["bare" (apply str (repeat 500 "https://example.com/word "))]
   ["entity" (apply str (repeat 1000 "word &amp; word "))]
   ["brackets" (apply str (repeat 1000 "[text] more "))]])

(defn -main [& args]
  (case (first args)
    "parts" (let [plain (apply str (repeat 2000 "hello world "))
                  text (corpus/reply 13 65536 true)
                  reads {:gfm true :forms true :math true :widgets nil}
                  t (fn [label ^long n f]
                      (f) (f)
                      (let [t0 (System/nanoTime)]
                        (dotimes [_ n] (f))
                        (println (format "%-28s %8.2f us/op" label
                                         (/ (- (System/nanoTime) t0) (* n 1000.0))))))]
              (t "getBytes plain" 2000 #(.getBytes plain))
              (t "long-array 34144" 2000 #(long-array 34144))
              (t "tree/document plain" 2000 #(jotdown.tree/document plain))
              (t "blocks/read plain" 2000 #(jotdown.blocks/read (jotdown.tree/document plain) reads))
              (t "parse plain" 2000 #(fd/parse plain))
              (t "parse reply" 300 #(fd/parse text)))
    "caps" (doseq [[name what text] (corpus/texts)]
             (let [^jotdown.tree.Document d (fd/parse text)]
               (println (format "%-12s bytes=%7d nodes=%6d capacity=%6d reserve=%6d%%"
                                name (alength (.getBytes ^String text)) (.node-count d)
                                (.capacity d) (quot (* 100 (.capacity d)) (max 1 (.node-count d)))))))
    "walktest" (let [^jotdown.tree.Document doc (jotdown.tree/document "x")
                     ^bytes markup (.getBytes "**b**")
                     ^bytes plain (.getBytes "abc")
                     stacks (jotdown.inline/stacks)
                     tbl (scan/stop-tables :math)
                     old (.own-buffer doc)
                     make-walk (fn [] (Walk. doc (atom {}) (atom {}) stacks 7 2 tbl nil old 1 0))
                     which (or (second args) "markup")
                     n (java.lang.Long/parseLong (or (nth args 2) "100000"))
                     _ (.reserve-exact doc (* 10 n))]
                 (if (= (nth args 3 nil) "fold")
                   (let [prof (require 'jolt.profile)
                         sample! (resolve 'jolt.profile/sample!)
                         stop! (resolve 'jolt.profile/stop-sampling!)
                         wf (resolve 'jolt.profile/write-folded)]
                     (sample! {:interval-ms 1})
                     (dotimes [_ n]
                       (.text-in (make-walk) 0 (if (= which "markup") markup plain) 0))
                     (stop!)
                     (wf "/tmp/walk.folded"))
                   (dotimes [_ n]
                     (.text-in (make-walk) 0 (if (= which "markup") markup plain) 0)))
                 (println "count" (.node-count doc)))
    "ctorloop" (let [^jotdown.tree.Document doc (jotdown.tree/document "x")
                      bs (.source-bytes doc)
                      at (atom nil)
                      stacks (jotdown.inline/stacks)
                      tbl (scan/stop-tables :math)]
                  (dotimes [_ 30000000]
                    (Inline. doc at at stacks bs 0 0 0 tbl nil 2
                             0 0 0 0 4294967296 0 0 0 0
                             0 0 -1 -1)))
    "micro2" (let [t (fn [label ^long n f]
                       (f) (f)
                       (let [t0 (System/nanoTime)]
                         (dotimes [_ n] (f))
                         (println (format "%-28s %8.2f ns/op" label
                                          (/ (double (- (System/nanoTime) t0)) n)))))
                   ^jotdown.tree.Document doc (jotdown.tree/document "hello world")
                   _ (.reserve-exact doc 2000000)
                   ns (.nodes-array doc)
                   ks (jotdown.tree/kind :text 0)]
               (t "arena-push" 1000000 #(jotdown.tree/arena-push ns 0 0 ks 0 1))
               (t "document push hint" 1000000 #(.push doc 0 ks 4294967296))
               (t "document make" 1000000 #(.make doc ks 0 1))
               (t "vector 2" 1000000 #(vector 1 2))
               (t "vector literal" 1000000 #(do [1 2] 1))
               (t "let destructure" 1000000 #(let [[a b] [1 2]] (+ a b)))
               (t "first second" 1000000 #(let [v [1 2]] (+ (first v) (second v))))
               (t "aget +" 1000000 #(aget ns 3))
               (let [^longs arr (long-array 64)]
                 (t "aset long" 1000000 #(aset arr 0 7))
                 (t "aget long" 1000000 #(aget arr 0)))
               (let [^jotdown.tree.Document doc (jotdown.tree/document "x")
                     bs (.source-bytes doc)
                     at (atom nil)
                     stacks (jotdown.inline/stacks)
                     marks 2
                     tbl (scan/stop-tables :math)
                     ctor (fn []
                            (Inline. doc at at stacks bs 0 0 0 tbl nil marks
                                     0 0 0 0 4294967296 0 0 0 0
                                     0 0 -1 -1))]
                 (t "Inline ctor 24 fields" 100000 ctor))
               (let [^bytes big (apply byte-array (repeat 65536 (byte 97)))
                     table (scan/stop-tables :math)]
                 (t "scan/stop 64k" 1000 #(scan/stop big 0 table))
                 (t "long-array 65536" 1000 #(long-array 65536)))
               (let [^bytes bs (.getBytes "https://example.com/word ")
                     table (scan/stop-tables :math)]
                 (t "scan/stop url" 1000000 #(scan/stop bs 0 table))
                 (t "address-end url" 1000000 #(scan/address-end bs 0 8))
                 (t "classify-delims **" 1000000 #(scan/classify-delims bs 7 42))
                 (t "byte-array 24" 1000000 #(byte-array 24))))
    "folded" (let [text (or (corpus/text-by-name (second args)) (throw (ex-info "no text" {})))
                   out (or (nth args 2) "/tmp/jotdown.folded")
                   prof (require 'jolt.profile)
                   sample! (resolve 'jolt.profile/sample!)
                   stop! (resolve 'jolt.profile/stop-sampling!)
                   write-folded (resolve 'jolt.profile/write-folded)]
               (sample! {:interval-ms 1})
               (dotimes [_ 300] (fd/parse text))
               (stop!)
               (write-folded out)
               (println out))
    "profile" (profile-corpus (or (second args) "reply, 64 KB"))
    "profileone" (let [label (second args)
                       runs (java.lang.Long/parseLong (or (nth args 2) "1000"))
                       text (some (fn [[l t]] (when (= l label) t)) (unit-cases))
                       prof (require 'jolt.profile)
                       sample! (resolve 'jolt.profile/sample!)
                       stop! (resolve 'jolt.profile/stop-sampling!)
                       report (resolve 'jolt.profile/sample-report)]
                   (sample! {:interval-ms 1})
                   (dotimes [_ runs] (fd/parse text))
                   (stop!)
                   (report {:limit 25}))
    "tinyops" (let [t (fn [label n f]
                       (let [s (f) s (f) t0 (System/nanoTime)]
                         (dotimes [_ 5] (f))
                         (println (format "%-26s %8.2f ns/op" label (/ (- (System/nanoTime) t0) (* 5.0 n))))))
                   text "x"
                   reads {:gfm true :forms true :math true :widgets nil}]
               (t "tree/document" 20000 #(dotimes [_ 20000] (jotdown.tree/document text)))
               (let [doc0 (jotdown.tree/document "")
                     bs (.source-bytes doc0)
                     inf (long-array 512)
                     atoms (atom nil)
                     scan (jotdown.widgets.tags/scan-of "")]
                 (t "Blocks ctor" 20000 #(dotimes [_ 20000] (Blocks. bs doc0 inf atoms atoms 0 nil scan 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))))
               (t "tree/document empty" 20000 #(dotimes [_ 20000] (jotdown.tree/document "")))
               (t "blocks/read empty" 20000 #(dotimes [_ 20000] (jotdown.blocks/read (jotdown.tree/document "") reads)))
               (let [^jotdown.tree.Document doc (jotdown.tree/document text)]
                 (t "blocks/read fresh doc" 20000 #(dotimes [_ 20000] (jotdown.blocks/read (jotdown.tree/document text) reads)))
                 )
               (t "parse-as" 20000 #(dotimes [_ 20000] (fd/parse text)))
               (t "getBytes default" 100000 #(dotimes [_ 100000] (.getBytes text)))
               (t "getBytes utf8" 100000 #(dotimes [_ 100000] (.getBytes text "UTF-8")))
               (t "scan-of empty" 20000 #(dotimes [_ 20000] (jotdown.widgets.tags/scan-of "")))
               (t "refs/refs" 20000 #(dotimes [_ 20000] (jotdown.refs/refs)))
               (t "notes/notes" 20000 #(dotimes [_ 20000] (jotdown.notes/notes)))
               (t "buffer 0" 20000 #(dotimes [_ 20000] (jotdown.tree/buffer 0)))
               (let [cs (java.nio.charset.Charset/forName "UTF-8")]
                 (t "getBytes charset" 100000 #(dotimes [_ 100000] (.getBytes text cs)))))
    "tinyone" (let [which (second args)
                    n (java.lang.Long/parseLong (or (nth args 2) "200000"))
                    reads {:gfm true :forms true :math true :widgets nil}]
                (case which
                  "doc" (dotimes [_ n] (jotdown.tree/document "x"))
                  "blocks0" (dotimes [_ n] (jotdown.blocks/read (jotdown.tree/document "") reads))
                  "blocks" (dotimes [_ n] (jotdown.blocks/read (jotdown.tree/document "x") reads))
                  "parse" (dotimes [_ n] (fd/parse "x"))
                  "vec" (dotimes [_ n] (let [x (vector 1 2 3)] x))
                  nil))
    "profiletiny" (let [prof (require 'jolt.profile)
                        sample! (resolve 'jolt.profile/sample!)
                        stop! (resolve 'jolt.profile/stop-sampling!)
                        report (resolve 'jolt.profile/sample-report)]
                    (sample! {:interval-ms 1})
                    (dotimes [_ 20000] (fd/parse "x"))
                    (stop!)
                    (report {:limit 12}))
    "bold1" (let [text "**b** "]
               (dotimes [_ 3] (dotimes [_ 5000] (fd/parse text))))
    "plainx" (let [text (apply str (repeat 500 "word word word "))]
               (dotimes [_ 3] (dotimes [_ 20] (fd/parse text))))
    "classifies" (let [^bytes bs (.getBytes "**bold** and *em* ")]
                   (dotimes [_ 3] (dotimes [_ 200000] (scan/classify-delims bs 0 42))))
    "stops" (let [^bytes bs (.getBytes "word word word **bold** and [link](url) text.")]
              (dotimes [_ 3] (dotimes [_ 200000] (scan/stop bs 0 (scan/stop-tables :math)))))
    "pushes" (let [^jotdown.tree.Document doc (jotdown.tree/document "hello world")]
               (.reserve-exact doc 1000000)
               (let [ks (jotdown.tree/kind :text 0)]
                 (dotimes [_ 3] (dotimes [_ 100000] (.push doc 0 ks 4294967296)))))
    "loop" (let [text (corpus/reply 13 65536 true)
                 rounds (java.lang.Long/parseLong (or (second args) "30"))]
             (dotimes [_ rounds] (fd/parse text)))
    "strong" (let [text (apply str (repeat 1000 "**bold** "))
                   rounds (java.lang.Long/parseLong (or (second args) "1000"))]
               (dotimes [_ 3] (fd/parse text))
               (let [t0 (System/nanoTime)]
                 (dotimes [_ rounds] (fd/parse text))
                 (println (format "strong: %.3f ms avg" (/ (- (System/nanoTime) t0) (* rounds 1e6))))))
    "unit" (let [rounds (java.lang.Long/parseLong (or (second args) "20"))
                 cases (unit-cases)]
             (doseq [[label ^String text] cases]
               (dotimes [_ 3] (fd/parse text))
               (let [times (for [_ (range rounds)]
                             (let [t0 (System/nanoTime)] (fd/parse text) (- (System/nanoTime) t0)))]
                 (println (format "%-12s %8.3f ms  %6d B" label
                                  (/ (apply min times) 1e6)
                                  (alength (.getBytes text)))))))
    "lines" (let [text (corpus/reply 13 65536 true)
                  prof (require 'jolt.profile)
                  sample! (resolve 'jolt.profile/sample!)
                  stop! (resolve 'jolt.profile/stop-sampling!)
                  lines (resolve 'jolt.profile/sample-lines)]
              (sample! {:interval-ms 1 :depth 32})
              (dotimes [_ 30] (fd/parse text))
              (stop!)
              (doseq [l (take 30 (lines))]
                (println (format "%6.1f %4d %-30s %s:%s" (:self-ms l) (:samples l) (or (:fn l) "")
                                 (some-> (:file l) (str/split #"/") last) (:line l)))))
    "stats" (let [text (corpus/reply 13 65536 true)
                  doc (fd/parse text)
                  lines (count (re-seq #"\n" text))]
              (letfn [(walk [n] (inc (reduce + 0 (map walk (fd/children n)))))]
                (println "bytes" (alength (.getBytes ^String text))
                         "lines" lines
                         "top blocks" (count (fd/blocks doc))
                         "nodes" (dec (walk (fd/root doc))))))
    "micro" (let [doc (jotdown.tree/document (apply str (repeat 1000 "word word word ")))
                   parent 0
                   t (fn [label n f]
                       (let [_ (f) t0 (System/nanoTime)]
                         (dotimes [_ 10] (f))
                         (println (format "%-32s %8.2f ns/op" label (/ (- (System/nanoTime) t0) (* 10.0 n))))))
                   ; pre-grow the arena
                   _ (dotimes [_ 20000] (.push doc 0 (jotdown.tree/kind :text 0) 4294967296))]
               (t "node-count (no-op method)" 200000 #(dotimes [i 200000] (.node-count doc)))
               (t "span-start (aget method)" 200000 #(dotimes [i 200000] (.span-start doc 10)))
               (t "set-span" 200000 #(dotimes [i 200000] (.set-span doc 10 i (+ i 5))))
               (t "push (grow-less via reserve)" 200000 #(do (.reserve doc 1) (.push doc 0 (jotdown.tree/kind :text 0) 4294967296)))
               (let [ks (jotdown.tree/kind :text 0)
                     n (.node-count doc)]
                 (t "make via push" 200000 #(do (.reserve doc 1) (.push doc 0 ks 4294967296))))
               (let [bs (.getBytes "word word word word word word word ")]
                 (t "scan/stop" 200000 #(do (scan/stop bs 0 (scan/stop-tables :math)) 1))
                 (t "classify-delims" 200000 #(do (scan/classify-delims bs 0 42) 1))))
    "ops" (let [t (fn [label n f]
                    (let [s (f) s (f) t0 (System/nanoTime)]
                      (dotimes [_ 10] (f))
                      (println (format "%-28s %9.2f ns/op  (%d)" label (/ (- (System/nanoTime) t0) (* 10.0 n)) s))))
                ^bytes bs (.getBytes "word word word word **bold** word word word ")
                table (scan/stop-tables :math)
                ^jotdown.tree.Document doc (jotdown.tree/document "hello")
                _ (.reserve-exact doc 200000)
                _ (.push doc 0 (jotdown.tree/kind :text 0) 4294967296)
                texts (jotdown.tree/kind :text 0)]
            (t "scan/stop" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (scan/stop bs 0 table))) s))))
            (t "scan/classify-delims" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (scan/classify-delims bs 23 42))) s))))
            (let [^longs ns (.nodes-array doc)]
              (t "arena-push direct" 100000 (fn [] (loop [i 0 s 0] (if (< i 100000) (recur (inc i) (+ s (jotdown.tree/arena-push ns 10 0 texts 0 1))) s))))
              (let [big (long-array (* 11 700000))]
                (t "arena-push seq" 100000 (fn [] (loop [i 0 c 2] (if (< i 100000) (recur (inc i) (jotdown.tree/arena-push big c 0 texts 0 1)) c)))))
              (t "arena-make direct" 100000 (fn [] (loop [i 0 s 0] (if (< i 100000) (recur (inc i) (+ s (jotdown.tree/arena-make ns 10 texts 0 1))) s)))))
            (t "Document push" 10000 (fn [] (loop [i 0 s 0] (if (< i 10000) (recur (inc i) (+ s (.push doc 0 texts 1))) s))))
            (t "Document make" 10000 (fn [] (loop [i 0 s 0] (if (< i 10000) (recur (inc i) (+ s (.make doc texts 0 1))) s))))
            (t "Document span-start" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (.span-start doc 10))) s))))
            (t "scan/is-space" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (if (scan/is-space 32) 1 0))) s))))
            (let [z (long-array 0)]
              (t "native fill-longs 2p" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (do (scan/fill-longs z 0) (inc s))) s))))
              (t "native starts-with? 3p" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (if (scan/starts-with? bs 0 (.getBytes "word")) 1 0))) s))))
              (t "native find-until 5p" 200000 (fn [] (loop [i 0 s 0] (if (< i 200000) (recur (inc i) (+ s (scan/find-until bs 0 42 32))) s))))))
    "dump" (do (spit "/tmp/clj12.txt" (corpus/reply 12 8192 true))
               (spit "/tmp/clj13.txt" (corpus/reply 13 65536 true)))
    "quick" (run-bench 5)
    (run-bench 51)))
