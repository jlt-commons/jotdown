(ns jotdown.html
  "A document as HTML text, in the form the CommonMark and GFM specifications
  print their examples. The same tree reading as `jotdown.hiccup`, written to a
  `StringBuilder`; raw HTML in the source is passed through as written.
  `hiccup->html` writes Hiccup data (as `jotdown.core/->hiccup` returns it) as
  HTML, for custom renderers."
  (:require [clojure.string :as str]
            [jotdown.render :as render]))

(defn- append-escaped
  "`text` with `&`, `<`, `>` and `\"` escaped, as the specifications print it."
  [^StringBuilder out ^String text]
  (let [n (.length text)]
    (loop [i 0 start 0]
      (if (< i n)
        (let [c (.charAt text i)]
          (if (or (= c \&) (= c \<) (= c \>) (= c \"))
            (do (when (< start i)
                  (.append out text start i))
                (.append out (case c
                               \& "&amp;"
                               \< "&lt;"
                               \> "&gt;"
                               \" "&quot;"))
                (recur (inc i) (inc i)))
            (recur (inc i) start)))
        (when (< start n)
          (.append out text start n))))))

(defn- write-attrs
  [^StringBuilder out attrs]
  (when attrs
    (doseq [[k v] attrs]
      (when (and (some? v) (not (false? v)))
        (.append out \space)
        (.append out ^String (name k))
        (.append out "=\"")
        (when-not (true? v)
          (append-escaped out (if (string? v) v (str v))))
        (.append out \")))))

(defn- cr
  [^StringBuilder out]
  (let [n (.length out)]
    (when (and (pos? n) (not= \newline (.charAt out (dec n))))
      (.append out \newline))))

(deftype HtmlBuilder [^StringBuilder out]
  render/Builder
  (-open! [_ tag attrs flags]
    (when (pos? (bit-and flags render/flag-start-cr))
      (cr out))
    (.append out \<)
    (.append out ^String (name tag))
    (write-attrs out attrs)
    (.append out \>)
    (when (pos? (bit-and flags render/flag-open-nl))
      (.append out \newline))
    nil)

  (-close! [_ tag flags]
    (when (pos? (bit-and flags render/flag-close-cr))
      (cr out))
    (.append out "</")
    (.append out ^String (name tag))
    (.append out \>)
    (when (pos? (bit-and flags render/flag-end-nl))
      (.append out \newline))
    nil)

  (-void! [_ tag attrs flags]
    (when (pos? (bit-and flags render/flag-start-cr))
      (cr out))
    (.append out \<)
    (.append out ^String (name tag))
    (write-attrs out attrs)
    (if (pos? (bit-and flags render/flag-self-close))
      (.append out " />")
      (.append out \>))
    (when (pos? (bit-and flags render/flag-end-nl))
      (.append out \newline))
    nil)

  (-text! [_ text]
    (append-escaped out text)
    nil)

  (-raw! [_ text flags]
    (when (pos? (bit-and flags render/flag-start-cr))
      (cr out))
    (.append out ^String text)
    (when (pos? (bit-and flags render/flag-end-nl))
      (.append out \newline))
    nil))

(defn render
  "The document as the HTML the specifications expect of it."
  [doc]
  (let [out (StringBuilder.)
        builder (HtmlBuilder. out)]
    (render/render-document doc builder)
    (.toString out)))

(def html
  "The same as `render`."
  render)

;; ---- Hiccup data as HTML -----------------------------------------------------

(def ^:private void-tags
  #{:area :base :br :col :embed :hr :img :input :link :meta :param :source :track :wbr})

(defn- style-text
  [style]
  (if (map? style)
    (str/join ";" (map (fn [[k v]] (str (name k) ":" v)) style))
    (str style)))

(defn- append-attr
  [^StringBuilder out k v]
  (when (and (some? v) (not (false? v)))
    (.append out \space)
    (.append out ^String (name k))
    (.append out "=\"")
    (cond
      (true? v) nil
      (= k :style) (append-escaped out (style-text v))
      :else (append-escaped out (if (string? v) v (str v))))
    (.append out \")))

(defn- shorthand-attrs
  "The tag name and attributes a keyword such as `:div.viewer.wide#main`
  spells: a tag name and a map of classes and id."
  [tag]
  (let [s (name tag)
        n (.length s)
        at (loop [i 0]
             (if (and (< i n)
                      (let [c (.charAt s i)] (not (or (= c \.) (= c \#)))))
               (recur (inc i))
               i))
        base (subs s 0 at)
        parsed (loop [i at classes [] id nil]
                 (if (< i n)
                   (let [mark (.charAt s i)
                         end (loop [j (inc i)]
                               (if (and (< j n)
                                        (let [c (.charAt s j)] (not (or (= c \.) (= c \#)))))
                                 (recur (inc j))
                                 j))
                         part (subs s (inc i) end)]
                     (if (= mark \.)
                       (recur end (conj classes part) id)
                       (recur end classes part)))
                   [classes id]))
        [classes id] parsed
        attrs (cond-> {}
                (seq classes) (assoc :class (str/join " " classes))
                id (assoc :id id))]
    [base attrs]))

(defn- append-hiccup
  [^StringBuilder out value]
  (cond
    (nil? value) nil
    (string? value) (append-escaped out value)
    (vector? value)
    (if (keyword? (first value))
      (let [[tag-name shorthand] (shorthand-attrs (first value))
            attrs? (map? (second value))
            attrs (when attrs? (second value))
            attrs (if (seq shorthand) (merge shorthand attrs) attrs)
            children (if attrs? (nnext value) (next value))]
        (.append out \<)
        (.append out ^String tag-name)
        (when attrs
          (doseq [[k v] attrs] (append-attr out k v)))
        (if (contains? void-tags (keyword tag-name))
          (.append out " />")
          (do (.append out \>)
              (doseq [child children] (append-hiccup out child))
              (.append out "</")
              (.append out ^String tag-name)
              (.append out \>))))
      (doseq [child value] (append-hiccup out child)))
    (sequential? value) (doseq [child value] (append-hiccup out child))
    :else (.append out (str value))))

(defn hiccup->html
  "Hiccup data (a vector of elements, or one element) as HTML text. Strings
  are escaped, as text in Hiccup is."
  [hiccup]
  (let [out (StringBuilder.)]
    (append-hiccup out hiccup)
    (.toString out)))
