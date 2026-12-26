(ns jotdown.core-test
  "The examples of the CommonMark specification, and of GitHub's extensions to
  it: each read and printed as HTML is what the specification gives."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [html]]
            [jotdown.testing.spec :as spec]))

(defn- failures
  "The examples that read otherwise than expected, each with what it gave."
  [examples dialect]
  (into []
        (keep (fn [{:keys [number section markdown html expected]}]
                (let [expected (or expected html)
                      got (html (fd/parse-as markdown dialect))]
                  (when (not= got expected)
                    (str "# " number " " section
                         "\n  markdown " (pr-str markdown)
                         "\n  expected " (pr-str expected)
                         "\n  got      " (pr-str got))))))
        examples))

(deftest every-example-of-commonmark-reads-as-the-specification-says
  (let [examples (spec/examples spec/commonmark false)]
    (is (= 652 (count examples)))
    (let [failed (failures examples :commonmark)]
      (is (empty? failed)
          (str (count failed) " failed:\n" (str/join "\n" failed))))))

(defn- apart-from
  "The failures that are not one of the `known`, each named by how it starts."
  [failed known]
  (filter (fn [failure] (not-any? #(.startsWith ^String failure %) known)) failed))

(deftest commonmark-reads-the-same-with-githubs-extensions-on
  ;; But where an extension is what the example is about: a bare address, a tilde.
  (let [failed (failures (spec/examples spec/commonmark false) :github)
        other (apart-from failed ["# 608 Autolinks" "# 611 Autolinks"])]
    (is (empty? other) (str (count other) " failed:\n" (pr-str (vec other))))))

(deftest every-example-of-githubs-extensions-reads-as-github-says
  (let [examples (spec/examples spec/github true)
        _ (is (= 23 (count examples)))
        failed (failures examples :github)
        known ["# 629 " "# 630 " "# 631 "]
        other (apart-from failed known)]
    ;; A bare e-mail address is left as text: nothing an agent's reader does with one.
    (is (= (count known) (- (count failed) (count other))) (pr-str (vec failed)))
    (is (empty? other) (str (count other) " failed:\n" (pr-str (vec other))))))

(deftest a-text-cut-before-its-last-line-ending-reads-the-same
  ;; What a reply is while it still arrives: its last line has no ending yet.
  (let [differ (into []
                     (keep (fn [{:keys [number section markdown]}]
                             (when-let [cut (and (.endsWith ^String markdown "\n")
                                                 (subs markdown 0 (dec (count markdown))))]
                               ;; A line of blanks alone is not the same text without its ending.
                               (when-not (re-find #"[ \t\n]$" cut)
                                 (let [whole (fd/parse-as markdown :github)
                                       cut (fd/parse-as cut :github)]
                                   (when (not= (html whole) (html cut))
                                     (str "# " number " " section)))))))
                     (spec/examples spec/commonmark false))]
    (is (empty? differ) (pr-str (vec differ)))))

(deftest a-last-line-with-no-ending-stays-a-cut-of-the-source
  ;; A document's text is the source itself where it could be: nothing is copied
  ;; for a last line that has no ending yet.
  (doseq [text ["one\ntwo" "<div>\none\ntwo" "- one\n  two"]]
    (let [doc (fd/parse-as text :github)
          node (loop [node (first (fd/blocks doc))]
                 (if-let [inner (fd/first-child node)] (recur inner) node))
          read (fd/text node)]
      (is (and (string? read) (.contains ^String text read)) (pr-str text)))))

(deftest a-bare-address-starts-and-ends-where-the-npm-packages-does
  (let [examples (spec/examples spec/bare-links true)]
    (is (>= (count examples) 23) (str "found only " (count examples)))
    (let [failed (failures examples :github)]
      (is (empty? failed)
          (str (count failed) " failed:\n" (str/join "\n" failed))))))

(deftest a-line-reads-past-the-specifications-as-in-the-npm-package
  (let [examples (spec/examples spec/inlines true)]
    (is (>= (count examples) 6) (str "found only " (count examples)))
    (let [failed (failures examples :reply)]
      (is (empty? failed)
          (str (count failed) " failed:\n" (str/join "\n" failed))))))

(deftest what-the-differential-fuzz-found-reads-as-micromark-and-markdown-it-do
  ;; What the npm package's differential fuzz found both parsers reading wrongly,
  ;; where micromark and markdown-it agree with each other.
  (let [cases
        [;; A blank line after indented code in an item: the list is loose.
         ["+     _\n\n  t"
          "<ul>\n<li>\n<pre><code>_\n</code></pre>\n<p>t</p>\n</li>\n</ul>\n"]
         ;; A definition is a block of the item: a blank line before it loosens the list.
         ["- a\n\n  [r]: /u" "<ul>\n<li>\n<p>a</p>\n</li>\n</ul>\n"]
         ;; A list item that can interrupt the paragraph comes before a row of dashes.
         ["b\n- |" "<p>b</p>\n<ul>\n<li>|</li>\n</ul>\n"]
         ;; A header that is a pipe alone heads no table.
         ["|\n-|" "<p>|\n-|</p>\n"]]]
    (doseq [[markdown expected] cases]
      (is (= expected (html (fd/parse-as markdown :github))) (pr-str markdown)))))
