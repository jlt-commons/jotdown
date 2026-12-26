(ns jotdown.blocks.table
  "GitHub's tables: a row's cells, and the delimiter row that makes the line
  above it a header."
  (:require [jotdown.scan :as scan]
            [jolt.native :refer [native defnative]]))

(defnative trim-start-at
  "Where `text` from `from` to `to` starts, past its blanks."
  [text from to]
  (loop [i from]
    (if (and (< i to) (scan/blank-byte? (bit-and (aget text i) 0xff)))
      (recur (inc i))
      i)))

(defnative trim-end-at
  "Where `text` from `from` to `to` ends, past its blanks."
  [text from to]
  (loop [i to]
    (if (and (> i from) (scan/blank-byte? (bit-and (aget text (dec i)) 0xff)))
      (recur (dec i))
      i)))

(defn cells-into "Each cell of the row `text` from `row-start` to `row-end`, as where it starts
  and ends in it, written into `out` as pairs: the row cut at its pipes (but one
  after a backslash), an outer pipe at either end left out. How many cells there
  are."
  ^long [^bytes text ^long row-start ^long row-end ^longs out]
  (native ^:hold-gc [^bytes text ^long row-start ^long row-end ^longs out]
    (let [start (trim-start-at text row-start row-end)
          end (trim-end-at text row-start row-end)
          start (if (and (< start end) (== 124 (aget text start))) (inc start) start)
          end (if (and (> end start)
                       (== 124 (aget text (dec end)))
                       (or (< (- end row-start) 2)
                           (not= 92 (aget text (- end 2)))))
                (dec end)
                end)]
      (loop [i start from start count 0]
        (if (< i end)
          (let [c (aget text i)]
            (if (and (== c 124) (or (== i row-start) (not= 92 (aget text (dec i)))))
              (let [cs (trim-start-at text from i)
                    ce (trim-end-at text from i)
                    at (* 2 count)]
                (aset out at cs)
                (aset out (+ at 1) ce)
                (recur (inc i) (inc i) (inc count)))
              (recur (inc i) from count)))
          (let [cs (trim-start-at text from end)
                ce (trim-end-at text from end)
                at (* 2 count)]
            (aset out at cs)
            (aset out (+ at 1) ce)
            (inc count)))))))

(defn cells
  "Each cell of the row `text` from `start` to `end`, as `[start end]` pairs: the
  row cut at its pipes (but one after a backslash), an outer pipe at either end
  left out."
  [^bytes text ^long start ^long end]
  (let [^longs out (long-array (+ 2 (* 2 (inc (quot (- end start) 2)))))
        n (cells-into text start end out)]
    (mapv (fn [i] [(aget out (* 2 i)) (aget out (inc (* 2 i)))]) (range n))))

(defn align
  "A delimiter cell (`---`, `:--`, `--:`, `:-:`): how its column is aligned, as
  the arena's payload names it, or nil when it is none."
  [^bytes text ^long start ^long end]
  (let [left (and (< start end) (== 58 (aget text start)))
        right (and (> end (inc start)) (== 58 (aget text (dec end))))
        dashes-start (if left (inc start) start)
        dashes-end (if right (dec end) end)]
    (when (and (< dashes-start dashes-end)
               (scan/all-dashes? text dashes-start dashes-end))
      (cond (and left right) 2
            left 1
            right 3
            :else 0))))
