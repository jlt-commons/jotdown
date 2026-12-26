(ns jotdown.blocks.html
  "What opens each of the seven kinds of HTML block, and what closes the first
  five. The last two end at a blank line."
  (:require [clojure.string :as str]
            [jotdown.scan :as scan]
            [jotdown.tag :as tag])
  (:import [java.util Arrays]))

(def ^:private block-names
  "The elements a line may open a block of HTML with, whatever follows them."
  (set (str/split "address article aside base basefont blockquote body caption center col colgroup dd details dialog dir div dl dt fieldset figcaption figure footer form frame frameset h1 h2 h3 h4 h5 h6 head header hr html iframe legend li link main menu menuitem nav noframes ol optgroup option p param search section summary table tbody td tfoot th thead title tr track ul"
                 #" ")))

(def ^:private verbatim-names
  "The elements whose text is kept as written up to their closing tag."
  (set (str/split "script pre textarea style" #" ")))

(defn- named?
  "Whether `text` from `start` to `end` names one of `names`, whatever its case."
  [^bytes text start end names]
  (and (< start end)
       (contains? names (str/lower-case (String. ^bytes (Arrays/copyOfRange text start end))))))

(defn opens
  "The kind of HTML block the line `text` from `start` to `end` (which starts
  with `<`) opens, 1 to 7, or nil."
  [^bytes text start end]
  (let [rest (inc start)
        n end
        space (fn [at] (and (< at n) (scan/is-space (aget text at))))
        ascii-upper (fn [at] (and (< at n) (scan/is-ascii-alphabetic (aget text at))))]
    (cond
      (scan/starts-with? text rest (.getBytes "!--")) 2
      (scan/starts-with? text rest (.getBytes "?")) 3
      (scan/starts-with? text rest (.getBytes "![CDATA[")) 5
      (scan/starts-with? text rest (.getBytes "!")) (when (ascii-upper (inc rest)) 4)
      :else
      (let [closing (scan/starts-with? text rest (.getBytes "/"))
            name-start (if closing (inc rest) rest)
            name-end (loop [i name-start]
                       (if (and (< i n) (scan/is-ascii-alphanumeric (aget text i)))
                         (recur (inc i))
                         i))
            ends (or (>= name-end n)
                     (scan/is-space (aget text name-end))
                     (== 62 (aget text name-end)))
            self-closing (scan/starts-with? text name-end (.getBytes "/>"))]
        (cond
          (and (not closing) ends (named? text name-start name-end verbatim-names)) 1
          (and (named? text name-start name-end block-names) (or ends self-closing)) 6
          :else (when-let [tag-end (tag/tag text start n)]
                  (when (and (every? #(scan/is-space (aget text %)) (range tag-end n))
                             (not (pos? (scan/find-until text start tag-end 10))))
                    7)))))))

(defn holds
  "Whether the line holds `pattern`, which ends in a `>`: each `>` from `from`
  on looked at for what is before it."
  [^bytes line start end from pattern]
  (let [lead (dec (alength pattern))
        from (max from (+ start lead))]
    (loop [from from]
      (let [found (scan/find-until line from end 62)]
        (if (< found 0)
          false
          (if (scan/starts-with? line (- found lead) (Arrays/copyOfRange pattern 0 lead))
            true
            (recur (inc found))))))))

(defn closes-verbatim
  "Whether the line holds the closing tag of an element whose text is kept as
  written."
  [^bytes line start end]
  (loop [from start]
    (let [found (scan/find-until line from end 60)]
      (if (< found 0)
        false
        (let [rest (inc found)
              closing (and (< rest end) (== 47 (aget line rest)))
              name-start (if closing (inc rest) rest)
              name-end (loop [i name-start]
                         (if (and (< i end) (let [c (aget line i)]
                                              (or (scan/is-ascii-alphanumeric c) (== c 45))))
                           (recur (inc i))
                           i))]
          (if (and closing
                   (< name-end end)
                   (== 62 (aget line name-end))
                   (named? line name-start name-end verbatim-names))
            true
            (recur (inc found))))))))
