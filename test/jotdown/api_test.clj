(ns jotdown.api-test
  "The nextjournal.markdown-shaped API: parse and parse*, custom renderers,
  node->text, table-alignment, ->hiccup and ->html."
  (:require [clojure.test :refer [deftest is testing]]
            [jotdown.core :as md]
            [jotdown.hiccup :as hiccup]
            [jotdown.html :as html]))

(deftest parse-takes-options
  (is (= [[:p [:del "gone"]]] (md/hiccup (md/parse {:dialect :github} "~~gone~~\n"))))
  (is (= "<p><del>gone</del></p>\n" (md/html (md/parse {:dialect :github} "~~gone~~\n"))))
  (is (= "<p>$x$ and $$y$$</p>\n"
         (md/html (md/parse {:disable-inline-formulas true} "$x$ and $$y$$\n"))))
  (is (= "<p>A<a href=\"Note.\">^1</a></p>\n"
         (md/html (md/parse {:disable-footnotes true} "A[^1]\n\n[^1]: Note.\n")))))

(deftest parse-star-appends-fragments
  (let [doc (-> md/empty-doc
                (md/parse* "# Title")
                (md/parse* "## Section"))]
    (is (= [[:h1 "Title"] [:h2 "Section"]] (md/hiccup doc)))
    (is (= "<h1>Title</h1>\n<h2>Section</h2>\n" (md/html doc))))
  (let [whole (md/parse "**bo\n\nld**\n")
        doc (-> md/empty-doc (md/parse* "**bo") (md/parse* "ld**"))]
    (is (= (md/hiccup whole) (md/hiccup doc)))
    (is (= "<p>**bo</p>\n<p>ld**</p>\n" (md/html doc))))
  (testing "footnotes across fragments keep one numbering and one section"
    (let [doc (-> md/empty-doc
                  (md/parse* (str "some text[^n1] and[^n2].\n\n"
                                  "[^n1]: Some _nice_ explanation\n"
                                  "[^n2]: Some _nicer_ explanation\n"))
                  (md/parse* (str "some new text[^n2] and some own[^n3].\n\n"
                                  "[^n3]: Some _own_ explanation")))
          out (md/html doc)]
      (is (.contains ^String out "<p>some text<sup>1</sup> and<sup>2</sup>.</p>"))
      (is (.contains ^String out "<p>some new text<sup>2</sup> and some own<sup>3</sup>.</p>"))
      (is (= 1 (count (re-seq #"<section class=\"footnotes\">" out))))
      (is (= 3 (count (re-seq #"<li value=" out)))))))

(deftest parse-star-stream-keeps-chunks-continuous
  (let [chunks ["# Ti" "tle\n\n**bo" "ld** and `co" "de`\n\n```clj\n(+ 1" " 2)\n```\n\n[r]\n\n"
                "[r]: /u"]
        text (apply str chunks)
        expected (md/parse text)
        doc (reduce md/parse* md/empty-stream chunks)]
    (is (= (md/html expected) (md/html doc)))
    (is (= (md/hiccup expected) (md/hiccup doc))))
  (testing "a definition in a later chunk resolves an earlier reference"
    (is (= "<p><a href=\"/u\">x</a></p>\n"
           (md/html (-> md/empty-stream
                        (md/parse* "[x][r]\n\n")
                        (md/parse* "[r]: /u\n"))))))
  (testing "the same chunks as fragments stay separate"
    (is (= "<p>**bo</p>\n<p>ld**</p>\n"
           (md/html (-> md/empty-doc (md/parse* "**bo") (md/parse* "ld**")))))))

(deftest parse-star-carries-options-and-dialect
  (let [doc (md/parse* {:opts {:dialect :github}} "~~gone~~\n")]
    (is (= "<p><del>gone</del></p>\n" (md/html doc))))
  (let [doc (md/parse* {:stream true :disable-inline-formulas true} "$x$ and ")
        doc (md/parse* doc "$y$")]
    (is (= "<p>$x$ and $y$</p>\n" (md/html doc))))
  (testing "a document read in a dialect keeps it"
    (let [doc (-> (md/parse-as "" :github) (md/parse* "~~gone~~\n"))]
      (is (= "<p><del>gone</del></p>\n" (md/html doc)))))
  (testing "a widgets document keeps its catalog"
    (let [widgets {:blocks ["card"] :inlines [] :colors false}
          doc (-> (md/parse-widgets "" widgets)
                  (md/parse* "<card>\nBody.\n</card>\n"))]
      (is (= [[:form {:kind "Component"} [:p "Body."]]] (md/hiccup doc))))))

(deftest parse-star-single-arity-starts-from-empty-doc
  (is (= "<p>one</p>\n"
         (md/html (md/parse* "one")))
      "one string is one fragment")
  (is (= [[:p "one"]]
         (md/hiccup (md/parse* "one")))))

(deftest default-hiccup-renderers-agree-with-hiccup
  (let [texts ["# Heading\n\nText **bold** *em* ~~gone~~ `code`.\n"
               "- [x] done\n- a\n\n- loose\n"
               "3. one\n4. two\n"
               "> quote\n\n---\n\n```clojure\n(+ 1 2)\n```\n\n    indented\n"
               "| a | b |\n| :-: | --: |\n| 1 | 2 |\n"
               "A[^1] and [^2].\n\n[^1]: Note one.\n[^2]: Note two.\n"
               "$x$ and\n\n$$\ny\n$$\n"
               "a <b>c</b> d\n\n<div>\nhi\n</div>\n"
               "![alt *text*](img.png \"Pic\") [link](https://a.b/café \"T\")\n"
               "> [!WARNING] Downtime\n> The table locks.\n"
               "> [!TABS]\n> #### A\n> one\n> #### B\n> two\n"
               "<card>\n<body>hi</body>\n</card>\n"]
        widgets {:blocks ["card"] :inlines [] :colors false}
        docs (concat (map md/parse texts)
                     [(md/parse-widgets "<card>\n<badge>A2</badge>\n</card>\n" widgets)])]
    (doseq [doc docs]
      (is (= (hiccup/render doc) (md/->hiccup doc)) (pr-str (md/html doc)))
      (is (= (html/render doc) (md/->html doc)) (pr-str (md/html doc))))))

(deftest ->hiccup-accepts-strings-and-nodes
  (is (= [[:h1 "Hi"] [:p "there"]]
         (md/->hiccup "# Hi\n\nthere\n")))
  (let [doc (md/parse "# Hi\n\nthere\n")
        para (second (md/blocks doc))]
    (is (= [:p "there"] (md/->hiccup para)))))

(deftest custom-hiccup-renderers-transform-nodes
  (let [renderers (assoc md/default-hiccup-renderers
                         :document (partial md/into-hiccup [:div.viewer])
                         :heading (fn [ctx node]
                                    [:h2.custom (md/into-hiccup [:span] ctx node)])
                         :rule (constantly [:hr {:style {:border "2px dashed"}}])
                         :text (fn [_ctx node]
                                 [:span {:style {:color "#71717a"}} (md/node->text node)]))]
    (is (= [:div.viewer
            [:h2.custom [:span [:span {:style {:color "#71717a"}} "Hi"]]]
            [:hr {:style {:border "2px dashed"}}]]
           (md/->hiccup renderers "# Hi\n\n---\n")))
    (is (= (str "<div class=\"viewer\"><h2 class=\"custom\"><span>"
                "<span style=\"color:#71717a\">Hi</span></span></h2>"
                "<hr style=\"border:2px dashed\" /></div>")
           (md/->html renderers "# Hi\n\n---\n")))))

(deftest nextjournal-style-renderer-keys-work
  (let [renderers {:doc (partial md/into-hiccup [:div])
                   :em (partial md/into-hiccup [:i])
                   :ruler (constantly [:hr.fancy])
                   :bullet-list (partial md/into-hiccup [:ul.custom])}]
    (is (= [:div [:p [:i "x"]] [:ul.custom [:li "a"]] [:hr.fancy]]
           (md/->hiccup renderers "*x*\n\n- a\n\n---\n")))))

(deftest custom-renderer-can-wrap-the-default-one
  (let [renderers (assoc md/default-hiccup-renderers
                         :paragraph (fn [ctx node]
                                      [:div.p-container ((:default ctx) ctx node)]))]
    (is (= [[:div.p-container [:p "hi"]]]
           (md/->hiccup renderers "hi\n"))))
  (is (= 2 (md/transform (assoc md/default-hiccup-renderers
                                :document (fn [_ctx node]
                                            (count (md/children node))))
                         "# a\n\nb\n"))))

(deftest custom-paragraph-renderer-leaves-tight-lists-alone
  (let [renderers (assoc md/default-hiccup-renderers
                         :paragraph (partial md/into-hiccup [:p.loose]))]
    (is (= [[:ul [:li "a"]] [:p.loose "b"]]
           (md/->hiccup renderers "- a\n\nb\n")))))

(deftest custom-renderers-can-target-a-table-cell
  (let [renderers (assoc md/default-hiccup-renderers
                         :cell (fn [ctx node]
                                 (let [attrs (md/table-alignment node)
                                       tag (if (:head ctx) :th.custom :td.custom)]
                                   (md/into-hiccup (if attrs [tag attrs] [tag]) ctx node))))]
    (is (= [[:table
             [:thead [:tr [:th.custom {:text-align "center"} "a"]]]
             [:tbody [:tr [:td.custom {:text-align "center"} "1"]]]]]
           (md/->hiccup renderers "| a |\n| :-: |\n| 1 |\n")))))

(deftest node->text-reads-a-node-without-formatting
  (let [doc (md/parse "# Hi *there*\n\na\nb\n\n`code`")
        [heading para code] (md/blocks doc)
        em (second (md/children heading))]
    (is (= "Hi there" (md/node->text heading)))
    (is (= "a b" (md/node->text para)))
    (is (= "code" (md/node->text code)))
    (is (= "there" (md/node->text em)))
    (is (= "Hi " (md/node->text (md/first-child heading))))
    (is (= "code" (md/node->text (md/first-child code))))))

(deftest table-alignment-reads-cells-and-nextjournal-nodes
  (let [doc (md/parse-as "| a | b |\n| :-: | --: |\n| 1 | 2 |\n" :github)
        table (first (md/blocks doc))
        head-row (md/first-child table)
        cell (md/first-child head-row)]
    (is (= {:text-align "center"} (md/table-alignment cell)))
    (is (= {:text-align "right"} (md/table-alignment (md/next cell))))
    (is (= {:text-align "center"} (md/table-alignment {:alignment :center})))
    (is (= {:text-align "left"}
           (md/table-alignment {:attrs {:style "text-align:left"}})))))

(deftest ->html-handles-strings-documents-and-renderers
  (is (= "<h1>Hi</h1>\n<p><strong>there</strong></p>\n"
         (md/->html "# Hi\n\n**there**\n")))
  (let [doc (md/parse "# Hi\n")]
    (is (= (md/html doc) (md/->html doc)))
    (is (= "<h1>Hi</h1>\n" (md/->html doc))))
  (is (= "<p>a &lt; b &amp; c &gt; d &quot;q&quot;</p>"
         (md/->html (assoc md/default-hiccup-renderers
                           :paragraph (fn [ctx node]
                                        (md/into-hiccup [:p] ctx node)))
                    "a < b & c > d \"q\"\n"))))
