(ns jotdown.inline.auto
  "What reads as a link with no brackets of its own around the address:
  `<scheme:…>` and `<name@host>`, each as where it ends."
  (:require [jotdown.scan :as scan]))

(defn uri-end
  "`<scheme:…>` at `at`: where it ends, or nil."
  [^bytes text ^long at ^long n]
  (when (scan/is-ascii-alphabetic (scan/byte-of text (inc at)))
    (let [scheme (fn [c] (or (scan/is-ascii-alphanumeric c) (== c 46) (== c 43) (== c 45)))
          end (loop [end (+ at 2)]
                (if (and (< end n) (scheme (aget text end)))
                  (recur (inc end))
                  end))]
      (when (and (<= 3 (- end at) 33) (== 58 (scan/byte-of text end)))
        (loop [end (inc end)]
          (let [c (scan/byte-of text end)]
            (cond
              (>= end n) nil
              (== c 62) (inc end)
              (or (== c 60) (<= (bit-and 0xff c) 32)) nil
              :else (recur (inc end)))))))))

(def ^:private name-bytes
  "What the name before an `@` may hold, beside letters and digits."
  #{46 33 35 36 37 38 39 42 43 47 61 63 94 95 96 123 124 125 126 45})

(defn email-end
  "`<name@host>` at `at`: where it ends, or nil."
  [^bytes text ^long at ^long n]
  (let [end (loop [end (inc at)]
              (if (and (< end n)
                       (let [c (aget text end)]
                         (or (scan/is-ascii-alphanumeric c) (contains? name-bytes c))))
                (recur (inc end))
                end))]
    (when (and (> end (inc at)) (== 64 (scan/byte-of text end)))
      (loop [end end]
        (let [label (inc end)
              end (loop [end label]
                    (if (and (< end n)
                             (let [c (aget text end)]
                               (or (scan/is-ascii-alphanumeric c) (== c 45))))
                      (recur (inc end))
                      end))
              ;; A label starts with a letter or a digit and does not end in a dash.
              edges (and (scan/is-ascii-alphanumeric (scan/byte-of text label))
                         (not= 45 (aget text (dec end))))]
          (if (or (not edges) (> (- end label) 63))
            nil
            (let [c (scan/byte-of text end)]
              (cond
                (>= end n) nil
                (== c 46) (recur end)
                (== c 62) (inc end)
                :else nil))))))))

(defn more-closing
  "How many more `)` than `(` `text` from `from` to `to` holds."
  [^bytes text ^long from ^long to]
  (loop [i from balance 0]
    (if (< i to)
      (recur (inc i) (+ balance (cond (== 41 (aget text i)) 1 (== 40 (aget text i)) -1 :else 0)))
      balance)))
