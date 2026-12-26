(ns jotdown.blocks.table
  "GitHub's tables: a row's cells, and the delimiter row that makes the line
  above it a header."
  (:require [jotdown.scan :as scan]))

(defn cells
  "Each cell of the row `text` from `start` to `end`, as where it starts and ends
  in it: the row cut at its pipes (but one after a backslash), an outer pipe at
  either end left out."
  [^bytes text start end]
  (let [[start end] (scan/unpack (scan/trimmed text start end))
        start (if (and (< start end) (== 124 (aget text start))) (inc start) start)
        end (if (and (> end start)
                     (== 124 (aget text (dec end)))
                     (or (< end 2) (not= 92 (aget text (- end 2)))))
              (dec end)
              end)]
    (loop [from start look start found []]
      (let [pipe (scan/find-until text look end 124)]
        (if (< pipe 0)
          (conj found (scan/unpack (scan/trimmed text from end)))
          (if (or (== pipe start) (not= 92 (aget text (dec pipe))))
            (recur (inc pipe) (inc pipe) (conj found (scan/unpack (scan/trimmed text from pipe))))
            (recur from (inc pipe) found)))))))

(defn align
  "A delimiter cell (`---`, `:--`, `--:`, `:-:`): how its column is aligned, as
  the arena's payload names it, or nil when it is none."
  [^bytes text start end]
  (let [left (and (< start end) (== 58 (aget text start)))
        right (and (> end (inc start)) (== 58 (aget text (dec end))))
        dashes-start (if left (inc start) start)
        dashes-end (if right (dec end) end)]
    (when (and (< dashes-start dashes-end)
               (every? #(== 45 (aget text %)) (range dashes-start dashes-end)))
      (cond (and left right) 2
            left 1
            right 3
            :else 0))))
