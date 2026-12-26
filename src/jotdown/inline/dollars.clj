(ns jotdown.inline.dollars
  "When a single `$` opens or closes a formula: pandoc's rule, which GitHub
  follows, and a dollar sign by its own look (a price, a shell variable) never
  does. So `$x$` is a formula, and `$ x $`, `$a$5`, `costs $5 and $10`,
  `$HOME/bin and $PATH` and a shell line's `$(seq 1 12) ... $i` are text. A
  formula may start with a number (`$2 + 2 = 4$`): a `$` that looks like a price
  opens one when it closes and holds a sign only math writes (`math-sign`)."
  (:require [jotdown.scan :as scan]))

(def window
  "How far after a `$` its look is read: a price or a name is shorter."
  48)

(def ^:private magnitudes
  "The letters that may follow an amount: `$5k`, `$1.5M`."
  #{107 75 109 77 98 66})

(def ^:private amount-enders
  "What may follow an amount, beside a blank: punctuation, a dash, a slash."
  #{46 44 59 58 33 63 41 93 39 34 96 47 45})

(defn- ends-amount?
  "What may follow an amount: a blank, punctuation, a dash, a dash of Unicode's,
  or nothing."
  [^bytes rest from n]
  (if (>= from n)
    true
    (let [c (aget rest from)]
      (or (scan/is-blank c)
          (contains? amount-enders c)
          ;; `–` or `—`: 0xe2 0x80 0x93 or 0x94.
          (and (== c 0xe2) (<= (+ from 3) n) (== 0x80 (bit-and 0xff (aget rest (inc from))))
               (contains? #{0x93 0x94} (bit-and 0xff (aget rest (+ from 2)))))))))

(defn- amount?
  "Digits, with points and commas among them and a magnitude after, then what ends
  an amount."
  [^bytes after from to]
  (let [n (min to (+ from window))
        digit-or-separator (fn [c] (or (scan/is-ascii-digit c) (== c 46) (== c 44)))
        run (loop [i from]
              (if (and (< i n) (digit-or-separator (aget after i)))
                (recur (inc i))
                i))]
    (when (scan/is-ascii-digit (scan/byte-of after from))
      ;; A point or a comma inside the run may itself end the amount: `$10,`, `$1.5M`.
      (if (some #(or (== 46 (aget after %)) (== 44 (aget after %))) (range (inc from) run))
        true
        (let [magnitude (and (< run n) (contains? magnitudes (aget after run)))]
          (or (ends-amount? after run n)
              (and magnitude (ends-amount? after (inc run) n))))))))

(defn- variable?
  "An upper-case name of two characters or more, then what ends a path or a list;
  or of three or more, then a blank."
  [^bytes after from n]
  (let [first (scan/byte-of after from)
        name-char (fn [c] (or (scan/is-ascii-uppercase c) (scan/is-ascii-digit c) (== c 95)))]
    (when (or (scan/is-ascii-uppercase first) (== first 95))
      (let [name (loop [i from]
                   (if (and (< i n) (name-char (aget after i)))
                     (recur (inc i))
                     i))
            rest (scan/byte-of after name)]
        (cond
          (>= name n) (>= (- name from) 2)
          (contains? #{47 58 46 44 59 41 93 39 34 96} rest) (>= (- name from) 2)
          :else (and (>= (- name from) 3) (scan/is-blank rest)))))))

(defn- literal?
  "Whether the `$` at `at` is a dollar sign by what follows it: an amount (`$5`,
  `$1.5M`, `$50/month`) or a variable (`$HOME/bin`, `$PATH,`, `$PATH before`)."
  [^bytes text ^long at]
  (let [n (alength text)
        from (min n (inc at))]
    (or (amount? text from n)
        (variable? text from n))))

(defn opens?
  "Whether the single `$` at `at` can open a formula: something not blank follows
  it."
  [^bytes text ^long at]
  (let [n (alength text)]
    (and (< (inc at) n)
         (not (scan/is-blank (aget text (inc at))))
         (not (literal? text at)))))

(defn closes?
  "Whether the single `$` at `at` can close one: something not blank before it, no
  digit after it, no backslash that escapes it."
  [^bytes text ^long at]
  (let [n (alength text)]
    (if (or (zero? at)
            (scan/is-blank (aget text (dec at)))
            (and (< (inc at) n) (scan/is-ascii-digit (aget text (inc at)))))
      false
      (let [slashes (loop [i (dec at) count 0]
                      (if (and (>= i 0) (== 92 (aget text i)))
                        (recur (dec i) (inc count))
                        count))]
        (and (even? slashes) (not (literal? text at)))))))

(defn opens-priced?
  "Whether the single `$` at `at` looks like a price yet may open a formula: a
  number follows it. It does when the formula closes and holds a sign only math
  writes (`math-sign`)."
  [^bytes text ^long at]
  (amount? text (inc at) (alength text)))

(defn math-sign?
  "Whether a formula opened by a price-looking `$` holds a sign only math writes
  and no other `$`, which \"$5 and 7$\" and \"from $5 for $n^2$\" do not."
  [^bytes inner from to]
  (and (not-any? #(== 36 (aget inner %)) (range from to))
       (some #(contains? #{61 94 95 92 123 125 60 62} (aget inner %)) (range from to))))
