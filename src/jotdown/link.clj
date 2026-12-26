(ns jotdown.link
  "The parts of a link, as an inline link and a reference definition both write
  them: a label, a destination, a title.

  Each is a scan over the bytes, read as a native region: a link's parts are
  short, and the scan is where a link's cost is."
  (:require [jotdown.scan :as scan]
            [jolt.native :refer [native defnative]]))

(defn escape?
  "Whether `text[at]` is a backslash escaping punctuation."
  [^bytes text ^long at]
  (and (== 92 (scan/byte-of text at))
       (scan/is-ascii-punct (scan/byte-of text (inc at)))))

(defnative escape-at? [text at n]
  (if (and (< at n) (== 92 (aget text at)) (< (inc at) n))
    (let [c (bit-and (aget text (inc at)) 0xff)]
      (if (or (and (>= c 33) (<= c 47)) (and (>= c 58) (<= c 64))
              (and (>= c 91) (<= c 96)) (and (>= c 123) (<= c 126)))
        true
        false))
    false))

(defn label-end-raw "Where the label that starts at `text[at]` (a `[`) ends, past its `]`, or -1."
  [^bytes text ^long at ^long n]
  (native ^:hold-gc [^bytes text ^long at ^long n]
    (if (or (>= at n) (not (== 91 (aget text at))))
    -1
    (loop [end (inc at)]
      (if (>= end n)
        -1
        (let [c (aget text end)]
          (if (== c 93)
            (inc end)
            (if (== c 91)
              -1
              (let [end (if (== c 92) (+ end 2) (inc end))]
                (if (> (- end at) 1000) -1 (recur end)))))))))))

(defn label-end
  "The label that starts at `text[at]` (a `[`): where it ends, past its `]`, or
  nil."
  [^bytes text ^long at]
  (let [r (label-end-raw text at (alength text))]
    (when (>= r 0) r)))

(defn destination "The destination from `text[at]`, packed: its exclusive end plus one in the
  low 32 bits, and one bit past that when it was angle-bracketed; -1 when none.
  The start is `at` (one past it for the angle form), the end one less than the
  low bits, and the place after it the end, one past it for the angle form."
  [^bytes text ^long at ^long n]
  (native ^:hold-gc [^bytes text ^long at ^long n]
    (if (>= at n)
    -1
    (let [c0 (aget text at)]
      (if (== c0 60)
        ;; `<...>`
        (loop [end (inc at)]
          (if (>= end n)
            -1
            (let [c (aget text end)]
              (if (== c 62)
                (bit-or (inc end) (bit-shift-left 1 32))
                (if (or (== c 60) (== c 10))
                  -1
                  (if (escape-at? text end n)
                    (recur (+ end 2))
                    (recur (inc end))))))))
        (loop [end at depth 0]
          (if (< end n)
            (let [c (aget text end)]
              (if (escape-at? text end n)
                (recur (+ end 2) depth)
                (if (== c 40)
                  (if (== depth 32) -1 (recur (inc end) (inc depth)))
                  (if (and (== c 41) (== depth 0))
                    (if (or (> end at) (== (bit-and (aget text end) 0xff) 41))
                      (inc end)
                      -1)
                    (if (== c 41)
                      (recur (inc end) (dec depth))
                      (if (<= (bit-and c 0xff) 32)
                        (if (and (== depth 0) (or (> end at) (== (bit-and (aget text end) 0xff) 41)))
                          (inc end)
                          -1)
                        (recur (inc end) depth)))))))
            (if (and (== depth 0) (or (> end at) (== (bit-and (aget text end) 0xff) 41)))
              (inc end)
              -1))))))))

(defn title "The title from `text[at]`: where its closing quote is, or -1 when none. Its
  start is `at` one on, its end that place, and the place after it one on."
  [^bytes text ^long at ^long n]
  (native ^:hold-gc [^bytes text ^long at ^long n]
    (if (>= at n)
    -1
    (let [c (aget text at)
          close (if (== c 34) 34 (if (== c 39) 39 (if (== c 40) 41 0)))]
      (if (== close 0)
        -1
        (loop [end (inc at)]
          (if (>= end n)
            -1
            (let [b (aget text end)]
              (if (== b close)
                end
                (if (and (== b 40) (== close 41))
                  -1
                  (if (escape-at? text end n)
                    (recur (+ end 2))
                    (recur (inc end)))))))))))))

(defn spnl "Past spaces and tabs, and one line ending among them."
  [^bytes text ^long at ^long n]
  (native ^:hold-gc [^bytes text ^long at ^long n]
    (loop [at at lines 0]
    (if (< at n)
      (let [c (aget text at)]
        (if (and (== c 10) (== lines 0))
          (recur (inc at) 1)
          (if (or (== c 32) (== c 9))
            (recur (inc at) lines)
            at)))
      at))))
