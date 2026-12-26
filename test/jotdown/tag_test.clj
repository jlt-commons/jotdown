(ns jotdown.tag-test
  (:require [clojure.test :refer [deftest is]]
            [jotdown.tag :as tag]))

(defn- end-of
  [text]
  (let [bytes (.getBytes text)]
    (tag/html bytes 0 (alength bytes))))

(deftest tags-are-read-by-their-shape
  (is (= 3 (end-of "<a>x")))
  (is (= 6 (end-of "<br />")))
  (is (= 7 (end-of "</div >")))
  (is (= 26 (end-of "<a href=\"x>y\" b='c' d=e f>")))
  (is (= 13 (end-of "<a\n href='x'>")))
  (is (nil? (end-of "<a href=>")))
  (is (nil? (end-of "<a h*ref>")))
  (is (nil? (end-of "</a href>")))
  (is (nil? (end-of "<33>")))
  (is (nil? (end-of "< a>"))))

(deftest the-other-forms-end-at-their-close
  (is (= 15 (end-of "<!-- a -- b -->x")))
  (is (= 5 (end-of "<!-->x")))
  (is (= 6 (end-of "<!--->x")))
  (is (= 8 (end-of "<?php ?>")))
  (is (= 15 (end-of "<!DOCTYPE html>")))
  (is (= 16 (end-of "<![CDATA[a]]b]]>")))
  (is (nil? (end-of "<!-- open"))))
