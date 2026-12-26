(ns jotdown.notes
  "Footnotes (`[^label]: text`, referred to as `[^label]`): each definition
  kept by its label as the block pass reads it, numbered as the inline pass
  first meets a reference to it, then the ones referred to gathered at the
  document's end in that order. A definition leaves the flow where it was
  written; one never referred to leaves the tree."
  (:require [jotdown.refs :as refs]
            [jotdown.scan :as scan]
            [jotdown.tree :as tree])
  (:import [java.util Arrays]))

(defn notes
  "No footnotes yet."
  []
  (atom {:by-label {} :all [] :order []}))

(defn stop
  "Where a label that starts at `start` can end: the first `]` or blank from
  there, or the text's end (`end` when given)."
  ([^bytes text start] (stop text start (alength text)))
  ([^bytes text ^long start ^long end]
   (loop [i start]
     (if (and (< i end)
              (let [c (aget text i)]
                (not (or (== c 93) (scan/is-blank c)))))
       (recur (inc i))
       i))))

(defn label
  "The label of a footnote whose `[^` is right before `start`, ended at `stop`:
  at a `]`, with a character and no blank."
  [^bytes text ^long start ^long stop]
  (when (and (< start stop) (< stop (alength text)) (== 93 (aget text stop)))
    (String. ^bytes (Arrays/copyOfRange text start stop))))

(defn none?
  [notes]
  (empty? (:all @notes)))

(defn- key-of
  "A label as the footnotes are kept by it: the first definition's spelling
  decides nothing, only the label's letters."
  [label]
  (or (refs/folded label) (refs/normalize label)))

(defn define!
  "A definition of `label` at `node`: the first of a label is the one told."
  [notes label ^long node]
  (let [key (key-of label)]
    (swap! notes (fn [st]
                   (-> st
                       (update :all conj node)
                       (update :by-label (fn [by-label]
                                           (cond-> by-label
                                             (not (contains? by-label key)) (assoc key {:node node :number 0})))))))))

(defn refer!
  "The number of the footnote `label` names, given it now when this is its first
  reference; nil when no footnote has that label."
  [notes label]
  (let [key (key-of label)
        number (volatile! nil)]
    (swap! notes (fn [st]
                   (if-let [note (get (:by-label st) key)]
                     (if (zero? (:number note))
                       (let [order (conj (:order st) (:node note))
                             n (count order)]
                         (vreset! number n)
                         (-> st
                             (assoc :order order)
                             (assoc-in [:by-label key :number] n)))
                       (do (vreset! number (:number note))
                           st))
                     st)))
    @number))

(defn told
  "The footnote referred to `nth`, from 0, once one is."
  [notes ^long nth]
  (get (:order @notes) nth))

(defn gather!
  "Every definition taken out of the flow; those referred to put at the
  document's end, each with its number."
  [notes ^jotdown.tree.Document doc]
  (doseq [node (:all @notes)]
    (.unlink doc node))
  (when-let [order (seq (:order @notes))]
    (let [list (.push doc 0 (tree/kind :footnotes 0) 0)]
      (doseq [[place node] (map-indexed vector order)]
        (.append doc list node)
        (.set-num doc node (inc place))))))
