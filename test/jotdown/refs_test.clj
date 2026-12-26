(ns jotdown.refs-test
  (:require [clojure.test :refer [deftest is]]
            [jotdown.refs :as refs]
            [jotdown.tree :as tree]))

(deftest a-short-label-is-folded-as-any-label-is
  (let [whole (apply str (repeat 11 "a B\tc "))
        short (subs whole 0 (dec refs/short))
        whole (subs whole 0 refs/short)
        labels ["x"
                "Foo   BAR"
                " \t lead and trail \n "
                "a\u000bb\u000cc\rd\ne"
                ""
                "   "
                "snake_case-and.dots[1]"
                whole
                short]]
    (doseq [label labels]
      (is (= (refs/normalize label) (refs/folded label)) (pr-str label)))))

(deftest a-long-label-and-one-past-ascii-are-left-to-the-slow-way
  (is (nil? (refs/folded (apply str (repeat (inc refs/short) "a")))))
  (is (nil? (refs/folded "Straße"))))

(deftest a-link-finds-its-definition-whatever-the-case-and-the-spaces
  (let [own (tree/buffer 64)
        defs (-> (refs/refs)
                 (as-> r (do (is (some? (refs/define! r (.getBytes "[Foo  Bar]: /there\n") own 0))) r))
                 (as-> r (do (is (some? (refs/define! r (.getBytes "[\u0391\u0393\u03a9]: /greek\n") own 0))) r)))]
    (doseq [label ["foo bar" "FOO\tBAR" " foo\n bar " "\u03b1\u03b3\u03c9"]]
      (is (some? (refs/get-def defs label)) (pr-str label)))
    (is (nil? (refs/get-def defs "foobar")))))
