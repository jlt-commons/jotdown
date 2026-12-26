(ns jotdown.inline-test
  "A formula in a line and in a fence: the dollars, the brackets, the prices
  that are not formulas."
  (:refer-clojure :exclude [read])
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [html]]))

(defn- read
  "A text read as a reply, as HTML, without the paragraph around it."
  [text]
  (let [html (str/replace (html (fd/parse text)) #"\n+$" "")]
    (or (and (.startsWith ^String html "<p>")
             (.endsWith ^String html "</p>")
             (subs html 3 (- (.length html) 4)))
        html)))

(defn- formulas
  "The LaTeX of every formula `text` holds, in order."
  [text]
  (letfn [(walk [node out]
            (doseq [child (fd/children node)]
              (when (#{:math :math-block} (fd/kind child))
                (swap! out conj (fd/text child)))
              (walk child out)))]
    (let [out (atom [])]
      (walk (fd/root (fd/parse text)) out)
      @out)))

(deftest a-formula-between-single-dollars-is-its-latex
  (is (= "<span class=\"math\">x</span>" (read "$x$")))
  (is (= "a <span class=\"math\">b</span>, c" (read "a $b$, c")))
  (is (= ["E = mc^2"] (formulas "$E = mc^2$")))
  (is (= ["10^6" "2x" "AB" "x_i"] (formulas "$10^6$ and $2x$ and $AB$ and $x_i$")))
  (is (= ["AB = CD"] (formulas "$AB = CD$"))))

(deftest an-address-in-angle-brackets-keeps-its-dollar
  ;; The npm package reads the same texts (`core/dollars.test.tsx`).
  (doseq [[address dest] [["https://a.b/users?$filter=name" "https://a.b/users?$filter=name"]
                          ["a$b@c.d" "mailto:a$b@c.d"]]]
    (is (= (str "See <a href=\"" dest "\">" address "</a>, for $5.")
           (read (str "See <" address ">, for $5."))))))

(deftest nothing-inside-a-formula-is-markdown
  (is (= ["a*b* `c` [d](e)"] (formulas "$a*b* `c` [d](e)$")))
  (is (= "<span class=\"math\">a &lt;b&gt; &amp; c</span>" (read "$a <b> & c$"))))

(deftest double-dollars-inline-are-a-formula-without-their-padding
  (is (= ["x + y"] (formulas "so $$x + y$$ holds")))
  (is (= ["x + y"] (formulas "so $$ x + y $$ holds")))
  (is (= ["a $ b"] (formulas "$$a $ b$$"))))

(deftest a-line-ending-inside-a-formula-is-a-space
  (is (= ["a + b"] (formulas "$a +\nb$")))
  (is (= ["a + b"] (formulas "> $a +\n> b$"))))

(deftest prices-and-shell-variables-stay-text
  (doseq [text ["costs $5 and $10"
                "$10, then"
                "$1.5M today"
                "$50/month or $500/year"
                "$5/GB"
                "$HOME/bin and $PATH"
                "$PATH, $HOME"
                "$PATH before"
                "$HOME/$PATH"]]
    (is (= text (read text)) (pr-str text)))
  (let [reply "Formula $a*b$, price $5 and $10, variables $HOME/bin and $PATH, command `echo $USER`."]
    (is (= "Formula <span class=\"math\">a*b</span>, price $5 and $10, variables $HOME/bin and $PATH, command <code>echo $USER</code>."
           (read reply))))
  (is (= "Formula <span class=\"math\">x</span> costs $5" (read "Formula $x$ costs $5"))))

(deftest a-formula-may-start-with-a-number-when-it-holds-a-sign-only-math-writes
  (is (= ["2 + 2 = 4"] (formulas "Sum: $2 + 2 = 4$.")))
  (is (= ["3 \\cdot 4"] (formulas "A step: $3 \\cdot 4$ here.")))
  ;; A price stays one: no closing dollar of its own look, or no sign only math writes.
  (is (= ["n^2"] (formulas "From $5 for $n^2$ rows")))
  (doseq [text ["$5 and $10 = cheap" "pay $5 now and 7$ later"]]
    (is (= text (read text)) (pr-str text))))

(deftest single-dollars-pair-by-pandocs-rule
  (let [shell "for i in $(seq 1 12); do printf 'line %s' $i; done"]
    (is (= shell (read shell))))
  (doseq [text ["$ x $" "$x $" "$a$5" "$ x" "a $" "$"]]
    (is (= text (read text)) (pr-str text)))
  ;; An escaped dollar closes nothing: it is part of the formula.
  (is (= ["a + \\$b"] (formulas "$a + \\$b$")))
  (is (= "$x$" (read "\\$x$"))))

(deftest a-dollar-that-pairs-with-nothing-in-its-paragraph-is-text
  (is (= "<p>$a</p>\n<p>b$</p>\n" (html (fd/parse "$a\n\nb$"))))
  (is (= "$$a$" (read "$$a$")))
  (is (= "<code>$x$</code>" (read "`$x$`"))))

(deftest a-dollar-fence-is-a-block-formula
  (let [doc (fd/parse "$$\n\\frac{a}{b}\n= c\n$$\n\nafter")
        block (first (fd/blocks doc))]
    (is (= :math-block (fd/kind block)))
    (is (= "\\frac{a}{b}\n= c" (fd/text block)))
    (is (= "<div class=\"math\">\\frac{a}{b}\n= c</div>\n<p>after</p>\n" (html doc))))
  ;; It interrupts a paragraph, and a longer run closes it; one left open runs to the end.
  (is (= ["x\n$$"] (formulas "text\n$$$\nx\n$$\n$$$\n")))
  (is (= ["x\ny"] (formulas "$$\nx\ny")))
  (is (= ["x"] (formulas "- $$\n  x\n  $$"))))

(deftest a-math-fence-is-a-block-formula
  (is (= ["a^2"] (formulas "```math\na^2\n```\n")))
  (is (= :math-block (fd/kind (first (fd/blocks (fd/parse "```math\na^2\n```\n")))))))

(deftest formulas-are-read-only-in-a-reply
  (doseq [dialect [:commonmark :github]]
    (is (= "<p>$x$</p>\n" (html (fd/parse-as "$x$" dialect))))
    (is (= "<p>$$\nx\n$$</p>\n" (html (fd/parse-as "$$\nx\n$$" dialect))) (str dialect))
    (is (= :code-block (fd/kind (first (fd/blocks (fd/parse-as "```math\nx\n```" dialect))))))))

(deftest unclosed-dollars-on-every-line-are-read-in-time
  (let [cases [(apply str (repeat 40000 "$a\n"))
               (apply str (repeat 40000 "$a $"))
               (apply str (repeat 40000 "$$a "))
               (str (apply str (repeat 40000 "$")) "x")
               (apply str (repeat 30000 "$5 $x "))
               (str "$a" (apply str (repeat 60000 "\\")) "$")
               (apply str (repeat 30000 "$\\\\\\$"))]
        started (System/nanoTime)]
    (doseq [case cases]
      (is (some? (first (fd/blocks (fd/parse case))))))
    (is (< (/ (- (System/nanoTime) started) 1000000.0) 10000)
        (str (/ (- (System/nanoTime) started) 1000000.0) " ms"))))
