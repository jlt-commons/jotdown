(ns jotdown.notes-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [html]]))

(deftest a-footnote-is-its-number-where-it-is-named-and-where-it-is-told
  (let [doc (fd/parse "A claim.[^a]\n\n[^a]: Its source.\n")]
    (is (= (str "<p>A claim.<sup>1</sup></p>\n<section class=\"footnotes\">\n<ol>\n"
                "<li value=\"1\">\n<p>Its source.</p>\n</li>\n</ol>\n</section>\n")
           (html doc)))
    (let [[para notes] (fd/blocks doc)
          reference (second (fd/children para))]
      (is (= :footnote-ref (fd/kind reference)))
      (is (= 1 (fd/start reference)))
      (is (= :footnotes (fd/kind notes)))
      (is (nil? (nth (fd/blocks doc) 2 nil)))
      (let [note (fd/first-child notes)]
        (is (= [:footnote 1] [(fd/kind note) (fd/start note)]))))))

(deftest footnotes-are-numbered-in-the-order-they-are-first-referred-to
  (let [text "[^b]: Bee.\n[^a]: Ay.\n\nFirst[^a], then[^b], again[^A].\n"
        html (html (fd/parse text))]
    (is (.startsWith ^String html "<p>First<sup>1</sup>, then<sup>2</sup>, again<sup>1</sup>.</p>\n")
        html)
    (is (.endsWith ^String html
                   "<li value=\"1\">\n<p>Ay.</p>\n</li>\n<li value=\"2\">\n<p>Bee.</p>\n</li>\n</ol>\n</section>\n")
        html)))

(deftest a-footnote-never-referred-to-is-not-in-the-tree
  (is (= "<p>Text.</p>\n" (html (fd/parse "Text.\n\n[^x]: Unused.\n"))))
  ;; The first definition of a label is the one told.
  (let [twice (html (fd/parse "A[^x]\n\n[^x]: One.\n\n[^x]: Two.\n"))]
    (is (and (.contains ^String twice "One.") (not (.contains ^String twice "Two."))) twice)))

(deftest a-reference-with-no-definition-stays-text
  (is (= "<p>A[^x] b</p>\n" (html (fd/parse "A[^x] b"))))
  (is (= "<p>A[^x]</p>\n" (html (fd/parse "A[^x]\n\n[^y]: Y.")))))

(deftest a-bang-before-a-footnote-is-an-exclamation-mark
  (is (= (str "<p>Wow!<sup>1</sup></p>\n<section class=\"footnotes\">\n<ol>\n"
              "<li value=\"1\">\n<p>N.</p>\n</li>\n</ol>\n</section>\n")
         (html (fd/parse "Wow![^1]\n\n[^1]: N.")))))

(deftest a-definition-takes-its-indented-lines-and-leaves-the-flow-where-it-was
  (let [text (str "Before[^n].\n\n[^n]: First line\n    goes on.\n\n    A second paragraph.\n\nAfter.\n")]
    (is (= (str "<p>Before<sup>1</sup>.</p>\n<p>After.</p>\n<section class=\"footnotes\">\n<ol>\n"
                "<li value=\"1\">\n<p>First line\ngoes on.</p>\n<p>A second paragraph.</p>\n</li>\n</ol>\n</section>\n")
           (html (fd/parse text))))))

(deftest a-footnote-may-refer-to-another-numbered-after-the-text-s-own
  (let [text "One[^a].\n\n[^a]: See[^c].\n[^c]: C.\n[^b]: B.\n\nTwo[^b].\n"
        html (html (fd/parse text))]
    (is (.startsWith ^String html "<p>One<sup>1</sup>.</p>\n<p>Two<sup>2</sup>.</p>\n") html)
    (is (.contains ^String html "<p>See<sup>3</sup>.</p>") html)
    (let [order (map #(.indexOf ^String html %) ["See" "<p>B." "<p>C."])]
      (is (apply <= order) html))))

(deftest footnotes-are-read-with-githubs-extensions-and-not-in-commonmark
  (let [text "A[^1]\n\n[^1]: N.\n"]
    (is (.contains ^String (html (fd/parse-as text :github)) "<sup>1</sup>"))
    (is (= "<p>A<a href=\"N.\">^1</a></p>\n" (html (fd/parse-as text :commonmark))))))

(deftest many-references-and-definitions-are-read-in-time
  (let [notes (str/join (map #(str "[^n" % "]: Note " % ".\n") (range 5000)))
        refs (str/join (map #(str "x[^n" % "] [^" (mod % 7)) (range 5000)))
        cases [(str refs "\n\n" notes)
               (str (apply str (repeat 30000 "[^")) "\n\n[^a]: b")
               (str (apply str (repeat 20000 "![^a]")) "\n\n[^a]: b")]
        started (System/nanoTime)]
    (doseq [case cases]
      (is (some? (first (fd/blocks (fd/parse case))))))
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 10000)
        (str (/ (- (System/nanoTime) started) 1000000.0) " ms"))))
