(ns jotdown.html
  "A document as HTML text, in the form the CommonMark and GFM specifications
  print their examples. The same tree reading as `jotdown.hiccup`, written to a
  `StringBuilder`; raw HTML in the source is passed through as written."
  (:require [jotdown.render :as render]))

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
