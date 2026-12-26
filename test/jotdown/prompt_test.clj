(ns jotdown.prompt-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.forms :as forms]))

(defn- markers
  "The names of the markers in `text`, in the order written; `[!KIND]` stands for
  any callout's."
  [text]
  (into []
        (comp (map #(first (str/split % #"\]"))) (remove #(= % "KIND")))
        (rest (str/split text #"\[!"))))

(defn- examples
  "The examples: each run of lines set in under a rule, as written at the left edge."
  []
  (let [prompt (str/trimr (slurp (io/resource "jotdown/prompt.md")))]
    (loop [lines (concat (str/split-lines prompt) ["" ""])
          found [] open (StringBuilder.)]
     (if (empty? lines)
       found
       (let [line (first lines)
             shown (and (.startsWith ^String line "  ") (subs line 2))]
         (cond
           shown (recur (rest lines) found (.append open (str shown "\n")))
           (and (str/blank? line) (pos? (.length open)) (not (.endsWith (.toString open) "\n\n")))
           (recur (rest lines) found (.append open "\n"))
           (zero? (.length open)) (recur (rest lines) found open)
           :else (recur (rest lines) (conj found (.toString open)) (StringBuilder.))))))))

(defn- quotes
  [node]
  (+ (if (= :quote (fd/kind node)) 1 0)
     (reduce + (map quotes (fd/children node)))))

(deftest every-form-read-is-taught-and-every-marker-taught-is-read
  (let [prompt (str/trimr (slurp (io/resource "jotdown/prompt.md")))
        taught (markers prompt)]
    (doseq [[name _ _] forms/forms]
      (is (some? (some #{name} taught)) (str "[!" name "] is read but not taught")))
    (doseq [name taught]
      (is (some? (forms/form name)) (str "[!" name "] is taught but not read")))))

(deftest each-example-reads-as-the-form-it-shows-and-leaves-no-quote
  (let [examples (examples)]
    (is (>= (count examples) 3) (pr-str examples))
    (doseq [example examples
            :let [shown (nth (forms/form (first (markers example))) 1)
                  doc (fd/parse example)
                  first (first (fd/blocks doc))]]
      (is (= shown (fd/kind first)) example)
      (is (some? (fd/first-child first)) (str "the form took nothing: " example))
      (is (zero? (quotes (fd/root doc))) example))))

(deftest tabs-end-at-the-rule-so-what-follows-is-not-in-the-last-one
  (let [tabs (first (filter #(.contains ^String % "[!TABS]") (examples)))
        text (str tabs "\nAfter the tabs.\n")
        doc (fd/parse text)
        kinds (mapv fd/kind (fd/blocks doc))]
    (is (= [:tabs :paragraph] kinds))
    (let [labels (count (filter #(.startsWith ^String % "#### ") (str/split-lines tabs)))]
      (is (= labels (count (fd/children (first (fd/blocks doc)))))))))
