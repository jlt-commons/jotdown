(ns jotdown.widgets-test
  "A component's attributes as written, and what a parse of its own keeps once
  moved into the document: a link's title, a table's alignments, a component
  inside a list item."
  (:require [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]))

(def catalog
  "The components a reply may hold in these tests."
  {:blocks ["card"] :inlines ["badge"] :colors true})

(deftest attributes-are-read-as-written
  (let [card (first (fd/blocks (fd/parse-widgets "<card a=1 b='x y' c={f({ k: \"}\" })} d />\n" catalog)))]
    (is (= [["a" [:word "1"]]
            ["b" [:text "x y"]]
            ["c" [:expr "f({ k: \"}\" })"]]
            ["d" :flag]]
           (vec (fd/attributes card))))))

(deftest a-key-written-twice-is-its-first-and-a-dollar-is-as-written
  (let [card (first (fd/blocks (fd/parse-widgets "<card a=1 label=\"a \\$5\" a=2 />\n" catalog)))]
    (is (= [["a" [:word "1"]] ["label" [:text "a \\$5"]]]
           (vec (fd/attributes card))))))

(deftest what-a-component-holds-keeps-its-titles-and-alignments
  (let [text "- <card>\n  [l](u \"t\")\n\n  | a |\n  |--:|\n  | b |\n  </card>\n"
        card (-> (fd/parse-widgets text catalog) fd/blocks first fd/first-child fd/first-child)
        paragraph (fd/first-child card)
        link (fd/first-child paragraph)
        table (fd/next paragraph)]
    (is (= :component (fd/kind card)))
    (is (= ["u" "t"] [(fd/dest link) (fd/title link)]))
    (is (= [:right] (vec (fd/aligns table))))))

(deftest a-let-written-as-an-assignment-is-read-as-its-expression
  (let [catalog {:blocks ["let" "metric" "card"] :inlines ["badge"] :colors true}
        text (str "<let rate = a > 0 ? \"/>\" : {b} />\n<let x= {c} />\n"
                  "<metric value={x}>\nAfter.\n")
        read (mapv (fn [block]
                     [(fd/kind block) (fd/name block) (vec (fd/attributes block))])
                   (fd/blocks (fd/parse-widgets text catalog)))
        expr (fn [key expr] [[key [:expr expr]]])]
    (is (= [[:component "let" (expr "rate" "a > 0 ? \"/>\" : {b}")]
            [:component "let" (expr "x" "c")]
            [:component "metric" (expr "value" "x")]
            [:paragraph "" []]]
           read))))
