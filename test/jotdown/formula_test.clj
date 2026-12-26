(ns jotdown.formula-test
  (:require [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.formula :as formula]
            [jotdown.testing :refer [html]]))

(deftest what-brackets-hold-is-a-formula-by-its-look
  ;; The npm package tells the same texts apart (`src/core/math-brackets.test.ts`).
  (doseq [tex ["x" "2n" "a, b" "f(x)" "x = y" "\\alpha" "95\\%" "kx + b"
               "\\int f dx dy" "n \\text{ is even or odd}"]]
    (is (formula/looks tex false false) (pr-str tex)))
  (doseq [tex ["" " " "optional" "see below" "rate = price times quantity" "note\\_that"
               "\\*" "`x`"]]
    (is (not (formula/looks tex false false)) (pr-str tex)))
  (is (formula/looks "x^2" true false))
  (doseq [tex ["1" "x" "link"]]
    (is (not (formula/looks tex true false)) (pr-str tex))))

(deftest latex-brackets-are-escapes-where-formulas-are-not-read
  (doseq [dialect [:commonmark :github]]
    (is (= "<p>(x)</p>\n<p>[ x^2 ]</p>\n"
           (html (fd/parse-as "\\(x\\)\n\n\\[ x^2 \\]" dialect))))))

(deftest a-formula-ends-with-its-line-whatever-the-line-ends-with
  (is (= "<p>a</p>\n<div class=\"math\">x\n= y</div>\n<p>b</p>\n"
         (html (fd/parse "a\r\n\\[\r\nx\r\n= y\r\n\\]\r\nb"))))
  (is (= "<p>[ x^2</p>\n" (html (fd/parse "\\[ x^2")))))

(deftest brackets-that-close-nothing-are-read-in-time
  (let [cases [(apply str (repeat 60000 "\\(a "))
               (apply str (repeat 60000 "\\[\n"))
               (apply str (repeat 60000 "\\[\nx\n"))
               (str (apply str (repeat 60000 "\\[ a = b\n")) "x\n\\]")
               (str "\\[\n" (apply str (repeat 60000 "x\n")) "\n\\]")
               (str "\\(" (apply str (repeat 200000 "{")))]
        started (System/nanoTime)]
    (doseq [case cases]
      (is (some? (first (fd/blocks (fd/parse case))))))
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 10000)
        (str (/ (- (System/nanoTime) started) 1000000.0) " ms"))))
