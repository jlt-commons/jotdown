(ns jotdown.render-test
  "The document as HTML text and as hiccup data: one reading of the tree,
  printed two ways. HTML is what the specifications expect; hiccup is plain
  Clojure data, a vector of nodes, that a renderer can draw."
  (:require [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.hiccup :as hiccup]
            [jotdown.html :as html]))

(deftest library-html-and-core-helper-agree
  (let [doc (fd/parse "# Hello **world**\n\nA `code` and *em*.\n")]
    (is (= (str "<h1>Hello <strong>world</strong></h1>\n"
                "<p>A <code>code</code> and <em>em</em>.</p>\n")
           (html/render doc)))
    (is (= (html/render doc) (fd/html doc)))))

(deftest hiccup-is-plain-data-for-the-tree
  (let [doc (fd/parse "# Hello **world**\n\nA [link](https://a.b).\n")
        data (fd/hiccup doc)]
    (is (= [[:h1 "Hello " [:strong "world"]]
            [:p "A " [:a {:href "https://a.b"} "link"] "."]]
           data))
    (is (= data (hiccup/render doc)))
    (is (vector? data))
    (is (every? #(and (vector? %) (keyword? (first %))) data))))

(deftest an-empty-document-is-empty-in-both
  (is (= "" (fd/html (fd/parse ""))))
  (is (= [] (fd/hiccup (fd/parse "")))))

(deftest text-is-escaped-in-html-and-kept-as-text-in-hiccup
  (let [doc (fd/parse "a < b & c > d \"q\"\n")]
    (is (= "<p>a &lt; b &amp; c &gt; d &quot;q&quot;</p>\n" (fd/html doc)))
    (is (= [[:p "a < b & c > d \"q\""]] (fd/hiccup doc)))))

(deftest line-breaks-are-text-in-hiccup-and-tags-in-html
  (let [doc (fd/parse "a\nb\n")]
    (is (= "<p>a\nb</p>\n" (fd/html doc)))
    (is (= [[:p "a\nb"]] (fd/hiccup doc))))
  (let [doc (fd/parse "a  \nb\n")]
    (is (= "<p>a<br />\nb</p>\n" (fd/html doc)))
    (is (= [[:p "a" [:br] "b"]] (fd/hiccup doc)))))

(deftest block-tags-and-list-tightness
  (let [doc (fd/parse "## Title\n\nA paragraph.\n\n---\n\n> quoted\n")]
    (is (= (str "<h2>Title</h2>\n<p>A paragraph.</p>\n<hr />\n"
                "<blockquote>\n<p>quoted</p>\n</blockquote>\n")
           (fd/html doc)))
    (is (= [[:h2 "Title"]
            [:p "A paragraph."]
            [:hr]
            [:blockquote [:p "quoted"]]]
           (fd/hiccup doc))))
  (let [doc (fd/parse "- a\n- b\n")]
    (is (= "<ul>\n<li>a</li>\n<li>b</li>\n</ul>\n" (fd/html doc)))
    (is (= [[:ul [:li "a"] [:li "b"]]] (fd/hiccup doc))))
  (let [doc (fd/parse "- a\n\n- b\n")]
    (is (= "<ul>\n<li>\n<p>a</p>\n</li>\n<li>\n<p>b</p>\n</li>\n</ul>\n" (fd/html doc)))
    (is (= [[:ul [:li [:p "a"]] [:li [:p "b"]]]] (fd/hiccup doc))))
  (let [doc (fd/parse "3. one\n4. two\n")]
    (is (= "<ol start=\"3\">\n<li>one</li>\n<li>two</li>\n</ol>\n" (fd/html doc)))
    (is (= [[:ol {:start 3} [:li "one"] [:li "two"]]] (fd/hiccup doc)))))

(deftest task-items-carry-checkbox-props
  (let [doc (fd/parse "- [ ] todo\n- [x] done\n")]
    (is (= (str "<ul>\n"
                "<li><input disabled=\"\" type=\"checkbox\"> todo</li>\n"
                "<li><input checked=\"\" disabled=\"\" type=\"checkbox\"> done</li>\n"
                "</ul>\n")
           (fd/html doc)))
    (is (= [[:ul
             [:li [:input {:disabled true :type "checkbox"}] " todo"]
             [:li [:input {:checked true :disabled true :type "checkbox"}] " done"]]]
           (fd/hiccup doc)))))

(deftest code-blocks-and-inline-code
  (let [doc (fd/parse "```clojure\n(+ 1 2)\n```\n\nUse `a < b`.\n")]
    (is (= (str "<pre><code class=\"language-clojure\">(+ 1 2)\n</code></pre>\n"
                "<p>Use <code>a &lt; b</code>.</p>\n")
           (fd/html doc)))
    (is (= [[:pre [:code {:class "language-clojure"} "(+ 1 2)\n"]]
            [:p "Use " [:code "a < b"] "."]]
           (fd/hiccup doc))))
  (let [doc (fd/parse "```\nplain\n```\n")]
    (is (= "<pre><code>plain\n</code></pre>\n" (fd/html doc)))
    (is (= [[:pre [:code "plain\n"]]] (fd/hiccup doc)))))

(deftest links-images-and-addresses
  (let [doc (fd/parse "[link](https://example.com/path?x=1&y=2 \"Title\") ![alt *text*](img.png \"Pic\")\n")]
    (is (= (str "<p><a href=\"https://example.com/path?x=1&amp;y=2\" title=\"Title\">link</a> "
                "<img src=\"img.png\" alt=\"alt text\" title=\"Pic\" /></p>\n")
           (fd/html doc)))
    (is (= [[:p
             [:a {:href "https://example.com/path?x=1&y=2" :title "Title"} "link"]
             " "
             [:img {:src "img.png" :alt "alt text" :title "Pic"}]]]
           (fd/hiccup doc))))
  (is (= "<p><a href=\"/caf%C3%A9\">a</a></p>\n"
         (fd/html (fd/parse "[a](/café)"))))
  (is (= [[:p [:a {:href "/caf%C3%A9"} "a"]]]
         (fd/hiccup (fd/parse "[a](/café)")))))

(deftest an-invalid-percent-escape-is-encoded-without-failing
  (doseq [[dest expected] [["a%" "a%25"]
                           ["%" "%25"]
                           ["foo%2" "foo%252"]
                           ["foo%20" "foo%20"]
                           ["%af" "%af"]]]
    (let [doc (fd/parse (str "[a](" dest ")"))]
      (is (= (str "<p><a href=\"" expected "\">a</a></p>\n")
             (fd/html doc))
          dest)
      (is (= [[:p [:a {:href expected} "a"]]]
             (fd/hiccup doc))
          dest))))

(deftest tables-head-body-and-alignments
  (let [doc (fd/parse "| a | b |\n| :-: | --: |\n| 1 | 2 |\n| 3 | 4 |\n")]
    (is (= (str "<table>\n<thead>\n<tr>\n"
                "<th align=\"center\">a</th>\n<th align=\"right\">b</th>\n"
                "</tr>\n</thead>\n<tbody>\n<tr>\n"
                "<td align=\"center\">1</td>\n<td align=\"right\">2</td>\n"
                "</tr>\n<tr>\n"
                "<td align=\"center\">3</td>\n<td align=\"right\">4</td>\n"
                "</tr>\n</tbody>\n</table>\n")
           (fd/html doc)))
    (is (= [[:table
             [:thead
              [:tr
               [:th {:align "center"} "a"]
               [:th {:align "right"} "b"]]]
             [:tbody
              [:tr
               [:td {:align "center"} "1"]
               [:td {:align "right"} "2"]]
              [:tr
               [:td {:align "center"} "3"]
               [:td {:align "right"} "4"]]]]]
           (fd/hiccup doc)))))

(deftest footnotes-are-sections-with-numbered-items
  (let [doc (fd/parse "A claim.[^a]\n\n[^a]: Its source.\n")]
    (is (= (str "<p>A claim.<sup>1</sup></p>\n"
                "<section class=\"footnotes\">\n<ol>\n"
                "<li value=\"1\">\n<p>Its source.</p>\n</li>\n"
                "</ol>\n</section>\n")
           (fd/html doc)))
    (is (= [[:p "A claim." [:sup "1"]]
            [:section {:class "footnotes"}
             [:ol [:li {:value 1} [:p "Its source."]]]]]
           (fd/hiccup doc)))))

(deftest formulas
  (let [doc (fd/parse "$x$ and\n\n$$\n\\frac{a}{b}\n$$\n")]
    (is (= (str "<p><span class=\"math\">x</span> and</p>\n"
                "<div class=\"math\">\\frac{a}{b}</div>\n")
           (fd/html doc)))
    (is (= [[:p [:span {:class "math"} "x"] " and"]
            [:div {:class "math"} "\\frac{a}{b}"]]
           (fd/hiccup doc)))))

(deftest raw-html-is-written-as-is-in-html-and-kept-as-text-in-hiccup
  (let [doc (fd/parse "a <b>c</b> d\n\n<div>\nhi\n</div>\n")]
    (is (= "<p>a <b>c</b> d</p>\n<div>\nhi\n</div>\n" (fd/html doc)))
    (is (= [[:p "a <b>c</b> d"]
            "<div>\nhi\n</div>"]
           (fd/hiccup doc)))))

(deftest forms-and-widgets-use-the-same-shape-in-both
  (let [doc (fd/parse "> [!WARNING] Downtime\n> The table locks.\n")]
    (is (= (str "<form kind=\"Callout(Warning)\">\n"
                "<p>The table locks.</p>\n</form>\n")
           (fd/html doc)))
    (is (= [[:form {:kind "Callout(Warning)"}
             [:p "The table locks."]]]
           (fd/hiccup doc))))
  (let [doc (fd/parse-widgets "<card title=\"Water\">\nBody.\n</card>\n"
                              {:blocks ["card"] :inlines [] :colors true})]
    (is (= "<form kind=\"Component\">\n<p>Body.</p>\n</form>\n" (fd/html doc)))
    (is (= [[:form {:kind "Component"} [:p "Body."]]] (fd/hiccup doc)))))

(deftest strike-and-widget-values-use-their-own-kinds
  (is (= [[:p [:del "gone"] " and " [:del "one"]]]
         (fd/hiccup (fd/parse "~~gone~~ and ~one~\n"))))
  (let [doc (fd/parse-widgets "A [ton]{.blue} and [o]{.green .mark}.\n"
                              {:blocks [] :inlines [] :colors true})]
    (is (= [[:p "A "
             [:form {:kind "Color { mark: false }"} "ton"]
             " and "
             [:form {:kind "Color { mark: true }"} "o"]
             "."]]
           (fd/hiccup doc)))))

(defn- hiccup-data?
  [x]
  (cond
    (string? x) true
    (vector? x)
    (and (keyword? (first x))
         (let [body (rest x)
               attrs? (and (seq body) (map? (first body)))
               attrs (when attrs? (first body))
               children (if attrs? (rest body) body)]
           (and (or (nil? attrs)
                    (and (every? keyword? (keys attrs))
                         (every? #(or (string? %) (number? %) (boolean? %))
                                 (vals attrs))))
                (every? hiccup-data? children))))
    :else false))

(deftest hiccup-is-standard-hiccup-data-everywhere
  (let [widgets {:blocks ["card" "state"] :inlines ["badge"] :colors true}
        docs [(fd/parse (str "# Heading\n\nText **bold** *em* ~~gone~~ `code`.\n\n"
                             "- [x] done\n- a\n\n> quote\n\n| a | b |\n|---|---|\n| 1 | 2 |\n\n"
                             "A[^1]\n\n[^1]: Note.\n\n$x$ and\n\n$$\ny\n$$\n"))
              (fd/parse "> [!TABS]\n> #### A\n> one\n> #### B\n> two\n")
              (fd/parse-widgets "<card>\n<badge>A2</badge>\n</card>\n" widgets)]]
    (doseq [doc docs
            :let [data (fd/hiccup doc)]]
      (is (vector? data))
      (is (every? hiccup-data? data) (pr-str data)))))
