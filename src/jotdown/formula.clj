(ns jotdown.formula
  "A formula in LaTeX's own brackets: `\\(…\\)` in a line, `\\[…\\]` on lines of
  its own. Both are also how Markdown writes a bracket that is only text, so
  what they hold must look like a formula."
  (:require [clojure.string :as str]
            [jotdown.scan :as scan])
  (:import [java.util Arrays]))

(defn bracket-end
  "Where the backslash of the `\\)` or `\\]` (`close`) that ends a formula written
  from `from` is; nil when another formula opens before it, so many `\\(` in a
  row cost one reading."
  [^bytes text ^long from ^long close]
  (let [open (if (== close 41) 40 91)]
    (loop [at from]
      (let [found (scan/find text at 92)]
        (when (>= found 0)
          (let [next (scan/byte-of text (inc found))]
            (cond
              (== next close) found
              (== next open) nil
              :else (recur (+ found 2)))))))))

(def ^:private signs (set "=^_{}<>+"))
(def ^:private gaps (set ".,;:"))

(defn looks
  "Whether `tex` is a formula: no code, no `**` and no two words side by side
  past its commands and braces (the first of three letters, so `dx dy` is none),
  and a sign only math writes, or, in a line, no word at all."
  [^String tex display alone]
  (let [n (.length tex)
        at (fn [i] (when (< i n) (.charAt tex i)))]
    (loop [i 0 sign false some false wordy false braced false letters 0 after false]
      (if (< i n)
        (let [first (.charAt tex i)
              next (at (inc i))
              [ch i sign]
              (cond
                (and (= first \\) next (scan/is-ascii-alphabetic (int next)))
                (let [j (loop [j (+ i 2)]
                          (if-let [c (at j)]
                            (if (scan/is-ascii-alphabetic (int c))
                              (recur (inc j))
                              j)
                            j))]
                  [\0 j true])
                (= first \\)
                [(if next \space \\) (if next (+ i 2) (inc i)) sign]
                :else [first (inc i) sign])
              sign (or sign (contains? signs ch))
              some (or some (not (scan/white-space? ch)))]
          (cond
            (or braced (= ch \{))
            (recur i sign some wordy (not= ch \}) 0 false)
            (scan/alphabetic? ch)
            (let [letters (inc letters)]
              (if (and after (= 2 letters))
                false
                (recur i sign some (or wordy (= 2 letters)) false letters after)))
            (or (= ch \`) (and (= ch \*) (= \* (at i))))
            false
            :else
            (let [gap (or (scan/white-space? ch) (contains? gaps ch))]
              (recur i sign some wordy false 0
                     (and gap (or (> letters 2) (and (zero? letters) after)))))))
        (or (and alone (pos? n))
            (and some (or sign (not (or display wordy)))))))))

(defn- trim-start
  [^String text]
  (let [n (.length text)
        s (loop [i 0]
             (if (and (< i n) (scan/white-space? (.charAt text i)))
               (recur (inc i))
               i))]
    (subs text s)))

(defn- trim
  "As Rust's `str::trim`: Unicode whitespace off both ends."
  [^String text]
  (let [n (.length text)
        s (loop [i 0]
               (if (and (< i n) (scan/white-space? (.charAt text i)))
                 (recur (inc i))
                 i))
        e (loop [i n]
             (if (and (> i s) (scan/white-space? (.charAt text (dec i))))
               (recur (dec i))
               i))]
    (subs text s e)))

(defn- blank?
  [^String text]
  (every? scan/white-space? text))

(def ^:private fence-marks ["```" "~~~" ">"])

(defn display
  "The formula that the `\\[` at `at` opens, and where it ends; nil when it is
  text. The `\\]` ends a line, and every line up to it stands where the first one
  does, past as much of a prefix as the source from `prefix-start` to
  `prefix-end`, inside the same quotes and items; none is blank or may open a
  quote, a fence or HTML."
  [^bytes text ^long prefix-start ^long prefix-end ^long at]
  (let [n (alength text)]
    (when-let [end (bracket-end text (+ at 2) 93)]
      (let [after (loop [i (+ end 2)]
                    (if (and (< i n) (or (== 32 (aget text i)) (== 9 (aget text i))))
                      (recur (inc i))
                      i))]
        ;; The `\]` ends its line.
        (when (or (>= after n) (let [c (aget text after)] (or (== c 10) (== c 13))))
          ;; What each line starts with: the marks of the quotes, and an item's as
          ;; the spaces under it.
          (let [prefix (String. ^bytes (Arrays/copyOfRange text prefix-start prefix-end))
                holder (apply str (map #(if (or (= % \>) (= % \tab)) % \space) prefix))
                [first & rest] (str/split (String. ^bytes (Arrays/copyOfRange text (+ at 2) (+ end 2))) #"\n")
                body (StringBuilder. first)
                whole (loop [lines rest]
                        (if-let [[^String line & more] (seq lines)]
                          (if (.startsWith line ^String holder)
                            (let [^String own (subs line (count holder))
                                  ^String start (trim-start own)
                                  tag (fn [c] (or (scan/is-ascii-alphabetic (int c))
                                                  (contains? #{\! \? \/} c)))
                                  html (and (.startsWith start "<")
                                            (< 1 (.length start))
                                            (tag (.charAt start 1)))
                                  opens (some (fn [^String f] (.startsWith start f)) fence-marks)]
                              (if (or html opens (empty? start))
                                ::none
                                (do (.append body \newline)
                                    (.append body ^String (str/replace own #"\r+$" ""))
                                    (recur more))))
                            ::none)
                          (.toString body)))]
            (when (string? whole)
              (let [^String whole whole]
                (when (and (>= (.length whole) 2))
                  (let [tex (trim (subs whole 0 (- (.length whole) 2)))]
                    (when (looks tex true (blank? first))
                      [tex (+ end 2)])))))))))))
