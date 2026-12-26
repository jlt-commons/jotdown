(ns jotdown.hiccup
  "A document as hiccup data: plain Clojure vectors, maps and strings, never
  HTML text. The document's blocks are returned as a vector of hiccup nodes; a
  renderer can take them as the children of a container (for example
  `(into [:vbox] (render doc))`). Raw HTML has no hiccup element of its own and
  is kept as a string, which a renderer escapes as text. The reading of the tree
  is the same one `jotdown.html` writes as text."
  (:require [jotdown.render :as render])
  (:import [java.util ArrayList]))

(defn- attrs-map
  [pairs]
  (when (seq pairs)
    (loop [m {} ps pairs]
      (if (seq ps)
        (let [[k v] (first ps)]
          (recur (assoc m k v) (next ps)))
        m))))

(defn- element-base
  [tag attrs]
  (if-let [m (attrs-map attrs)]
    [tag m]
    [tag]))

(defn- element-vector
  [tag attrs ^ArrayList children]
  (into (element-base tag attrs) children))

(defn- append-string
  [^ArrayList children ^String text]
  (when (pos? (.length text))
    (let [n (.size children)
          last (when (pos? n) (.get children (dec n)))]
      (if (instance? String last)
        (.set children (dec n) (str last text))
        (.add children text)))))

(deftype HiccupBuilder [^:unsynchronized-mutable frames
                        ^:unsynchronized-mutable tags
                        ^:unsynchronized-mutable attrs-stack]
  render/Builder
  (-open! [_ tag attrs flags]
    (set! tags (conj tags tag))
    (set! attrs-stack (conj attrs-stack attrs))
    (set! frames (conj frames (ArrayList.)))
    nil)

  (-close! [_ tag flags]
    (let [^ArrayList children (peek frames)
          element (element-vector (peek tags) (peek attrs-stack) children)]
      (set! frames (pop frames))
      (set! tags (pop tags))
      (set! attrs-stack (pop attrs-stack))
      (.add ^ArrayList (peek frames) element))
    nil)

  (-void! [_ tag attrs flags]
    (.add ^ArrayList (peek frames) (element-base tag attrs))
    nil)

  (-text! [_ text]
    (append-string (peek frames) text)
    nil)

  (-raw! [_ text flags]
    (append-string (peek frames) text)
    nil)

  Object
  (result [_]
    (into [] ^ArrayList (peek frames))))

(defn render
  "The document as hiccup data: a vector of its top-level nodes, each a
  `[:tag attrs? child ...]` vector where text children are strings."
  [doc]
  (let [builder (HiccupBuilder. [(ArrayList.)] [] [])]
    (render/render-document doc builder)
    (.result builder)))

(def hiccup
  "The same as `render`."
  render)
