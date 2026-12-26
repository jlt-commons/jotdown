(ns jotdown.link
  "The parts of a link, as an inline link and a reference definition both write
  them: a label, a destination, a title."
  (:require [jotdown.scan :as scan]))

(defn escape?
  "Whether `text[at]` is a backslash escaping punctuation."
  [^bytes text at]
  (and (== 92 (scan/byte-of text at))
       (scan/is-ascii-punct (scan/byte-of text (inc at)))))

(defn label-end
  "The label that starts at `text[at]` (a `[`): where it ends, past its `]`, or
  nil."
  [^bytes text at]
  (when (== 91 (scan/byte-of text at))
    (let [n (alength text)]
      (loop [end (inc at)]
        (if (>= end n)
          nil
          (let [c (aget text end)]
            (cond
              (== c 93) (inc end)
              (== c 91) nil
              (== c 92) (if (> (+ end 2) (+ at 1000)) nil (recur (+ end 2)))
              :else (if (> (inc end) (+ at 1000)) nil (recur (inc end))))))))))

(defn destination
  "The destination from `text[at]`: `[start end after]`, or nil."
  [^bytes text at]
  (let [n (alength text)
        done (fn [end depth]
               (if (or (not= depth 0)
                       (and (== end at) (not= 41 (scan/byte-of text end))))
                 nil
                 [at end end]))]
    (if (== 60 (scan/byte-of text at))
      (loop [end (inc at)]
        (if (>= end n)
          nil
          (let [c (aget text end)]
            (cond
              (== c 62) [(inc at) end (inc end)]
              (or (== c 60) (== c 10)) nil
              (escape? text end) (recur (+ end 2))
              :else (recur (inc end))))))
      (loop [end at depth 0]
        (if (< end n)
          (let [c (aget text end)]
            (cond
              (escape? text end) (recur (+ end 2) depth)
              ;; Deeper than any address goes: read no further, or text of `(` alone
              ;; is read again from each one.
              (and (== c 40) (== depth 32)) nil
              (== c 40) (recur (inc end) (inc depth))
              (and (== c 41) (zero? depth)) (done end depth)
              (== c 41) (recur (inc end) (dec depth))
              (<= (bit-and 0xff c) 32) (done end depth)
              :else (recur (inc end) depth)))
          (done end depth))))))

(defn title
  "The title from `text[at]`: `[start end after]`, or nil."
  [^bytes text at]
  (let [n (alength text)
        c (scan/byte-of text at)
        close (cond (== c 34) 34 (== c 39) 39 (== c 40) 41 :else nil)]
    (when close
      (loop [end (inc at)]
        (if (>= end n)
          nil
          (let [c (aget text end)]
            (cond
              (== c close) [(inc at) end (inc end)]
              (and (== c 40) (== close 41)) nil
              (escape? text end) (recur (+ end 2))
              :else (recur (inc end)))))))))

(defn spnl
  "Past spaces and tabs, and one line ending among them."
  [^bytes text at]
  (let [n (alength text)]
    (loop [at at lines 0]
      (if (and (< at n)
               (or (== 10 (aget text at)) (scan/is-space (aget text at)))
               (not (and (== 10 (aget text at)) (> lines 0))))
        (recur (inc at) (if (== 10 (aget text at)) 1 lines))
        at))))
