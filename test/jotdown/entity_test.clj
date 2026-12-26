(ns jotdown.entity-test
  (:require [clojure.test :refer [deftest is]]
            [jotdown.entity :as entity]
            [jotdown.tree :as tree]))

(defn- decoded
  "The reference `text` starts with, decoded: what it wrote, and where it ends."
  [text]
  (let [out (tree/buffer 16)
        end (entity/entity (.getBytes text) 0 out)]
    (when end [(.toString out) end])))

(deftest a-named-reference-is-its-characters
  (is (= ["&" 5] (decoded "&amp; x")))
  (is (= ["Æ" 7] (decoded "&AElig;")))
  (is (= ["\u200c" 6] (decoded "&zwnj;")))
  (is (= ["\u226b\u20d2" 5] (decoded "&nGt;")))
  (is (nil? (decoded "&AElig")) "no semicolon")
  (is (nil? (decoded "&nosuch;")))
  (is (nil? (decoded "&;"))))

(deftest a-numeric-reference-is-its-code-point
  (is (= ["#" 5] (decoded "&#35;")))
  (is (= ["\"" 6] (decoded "&#X22;")))
  (is (= ["\ufffd" 4] (decoded "&#0;")))
  (is (= ["\ufffd" 8] (decoded "&#xD800;")))
  (is (nil? (decoded "&#87654321;")) "too many digits")
  (is (nil? (decoded "&#;"))))

(deftest escapes-and-references-are-decoded-in-a-string
  (let [text "a\\*b &copy; \\q &nope; é"
        out (tree/buffer 16)]
    (entity/unescape (.getBytes text) 0 (alength (.getBytes text)) out)
    (is (= "a*b © \\q &nope; é" (.toString out)))))
