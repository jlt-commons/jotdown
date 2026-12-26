(ns jotdown.blocks-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.testing :refer [html]]))

(deftest an-html-block-closes-on-the-line-that-holds-its-close
  (let [long (apply str (repeat 300 "x"))
        cases [["<!-- a -->\nafter\n" 2]
               ["<!-- a\nb -->\nafter\n" 2]
               ["<!-- a > b ->\n-- >\nc -->\nafter\n" 2]
               ["<!-- a\nb\nafter\n" 1]
               ["   <!-- a -->\nafter\n" 2]
               ["<?php a > b\n?>\nafter\n" 2]
               ["<!DOCTYPE html>\nafter\n" 2]
               ["<![CDATA[ a ]>\n]]>\nafter\n" 2]
               ["<pre>\na > b\n</pre>\nafter\n" 2]
               ["<script>\nno close\nafter\n" 1]
               [(str "<!-- " long "\n" long " -->\nafter\n") 2]
               [(str "<!-- " long " > " long "\n" long "-->" long "\nafter\n") 2]]]
    (doseq [[text blocks] cases
            :let [doc (fd/parse text)]]
      (is (= blocks (count (fd/children (fd/root doc)))) (pr-str text))
      (let [quoted (str "> " (str/replace (str/replace text #"\n+$" "") "\n" "\n> "))
            quote (fd/first-child (fd/root (fd/parse quoted)))]
        (is (= blocks (count (fd/children quote))) (pr-str quoted))))))

(deftest what-follows-a-closed-comment-is-markdown-again
  (is (= "<!-- a\n*b* -->\n<p><em>c</em></p>\n"
         (html (fd/parse "<!-- a\n*b* -->\n*c*\n")))))
