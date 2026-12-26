(ns jotdown.testing.spec
  "Test-only: the examples of the specifications, from the files under
  `test/resources/jotdown/spec/`, the same files flowdown's two parsers read:
  CommonMark's, GitHub's for its extensions, and the dialect's own.

  An example is a fence of 32 backticks opened with `example` and the extension
  it is about, the Markdown, a line holding `.`, then the HTML it reads as;
  `→` stands for a tab. Each file's examples are numbered from 1, in order, as
  the specifications number them."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private fence "````````````````````````````````")

(defn- slurp-spec
  [name]
  (slurp (io/resource (str "jotdown/spec/" name))))

(def commonmark
  "CommonMark 0.31.2, its 652 examples."
  (slurp-spec "commonmark/spec.txt"))

(def github
  "GitHub Flavored Markdown's specification: CommonMark as it stood, and its extensions."
  (slurp-spec "github/gfm-spec.txt"))

(def bare-links
  "flowdown's own cases of GitHub's bare links."
  (slurp-spec "github/bare-links.txt"))

(def inlines
  "What flowdown reads otherwise than both specifications."
  (slurp-spec "forms/inlines.txt"))

(def forms
  "The dialect's forms: their markers and the cases both parsers must read alike."
  (slurp-spec "forms/spec.txt"))

(defn- untabs
  "The line with each `→` a tab, as the specifications write one."
  [line]
  (str/replace line "\u2192" "\t"))

(defn examples
  "The examples of a specification, numbered as the specification numbers them:
  all of them, or (`extensions` true) only those about an extension. GitHub's
  filter of raw HTML (`tagfilter`) is its renderer's, not a way of reading
  Markdown, and is left out. Each is `{:number :section :markdown :html}`."
  [spec extensions]
  (let [lines (str/split-lines spec)
        n (count lines)
        section-of (fn [line]
                     (let [rest (str/replace-first line #"^#+ " "")]
                       (when (not= rest line) (str/trim rest))))
        ;; The lines of an example up to its `.`, then those of its HTML up to the
        ;; closing fence; each with its ending back, and where the next starts.
        take-until (fn [from pred]
                     (loop [i from out []]
                       (if (and (< i n) (not (pred (str/trimr (nth lines i)))))
                         (recur (inc i) (conj out (str (untabs (nth lines i)) "\n")))
                         [(str/join out) (inc i)])))]
    (loop [i 0 number 0 section "" found []]
      (if (>= i n)
        found
        (let [line (nth lines i)
              trimmed (str/trimr line)]
          (if-let [tag (and (.startsWith trimmed fence)
                            (subs trimmed (count fence)))]
            (if-let [tag (and (.startsWith tag " example")
                              (str/trim (subs tag (count " example"))))]
              (let [[markdown j] (take-until (inc i) #(= % "."))
                    [html k] (take-until j #(= % fence))
                    number (inc number)
                    keep? (and (not= (str/blank? tag) extensions) (not= tag "tagfilter"))]
                (recur k number section
                       (if keep?
                         (conj found {:number number :section section
                                      :markdown markdown :html html})
                         found)))
              (recur (inc i) number section found))
            (recur (inc i) number (or (section-of line) section) found)))))))
