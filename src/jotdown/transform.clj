(ns jotdown.transform
  "The document's tree turned into Hiccup: a map of node kind to renderer, each
  renderer a function of a context and a node. The context carries `:renderers`
  (so a renderer can render its children through the same map, `:parent`, and
  the flags `:tight`, and `:head` for a table cell in a header row).

  A renderer returns any value a Hiccup element can hold; `nil` is dropped and
  adjacent strings are joined, so the default renderers give the same data as
  `jotdown.hiccup/render`. `into-markup` (exposed as `into-hiccup`) appends a
  node's rendered children to a Hiccup vector, which is all most custom
  renderers need."
  (:require [clojure.string :as str]
            [jotdown.render :as render]
            [jotdown.tree :as tree]))

(deftype Splice [xs]
  Object
  (splice-items [this] xs))

(defn- append-value
  "Append `value` to `out`, splicing a `Splice` and joining adjacent strings."
  [out value]
  (cond
    (nil? value) out
    (instance? Splice value) (reduce append-value out (.splice-items value))
    (and (string? value) (seq out) (string? (peek out)))
    (conj (pop out) (str (peek out) value))
    :else (conj out value)))

(defn ->text
  "The text of `node`, with no formatting: its own text where it has one (a
  code block, a formula, a text node), otherwise the text of its children. A
  soft line break reads as a space."
  ([node] (->text {} node))
  ([_ctx node]
   (let [^jotdown.tree.Node node (if (instance? jotdown.tree.Document node)
                                   (tree/root node)
                                   node)
         k (.kind node)]
     (cond
       (= k :soft-break) " "
       (tree/own-text? k) (.text node)
       :else
       (let [out (StringBuilder.)]
         (letfn [(walk [^jotdown.tree.Node n]
                   (loop [child (.first-child n)]
                     (when child
                       (let [ck (.kind child)]
                         (cond
                           (= ck :soft-break) (.append out " ")
                           (tree/own-text? ck) (.append out ^String (.text child))
                           (= ck :hard-break) nil
                           :else nil))
                       (walk child)
                       (recur (.next child)))))]
           (walk node))
         (.toString out))))))

(defn table-alignment
  "The Hiccup attributes that align a table cell's column, as a map with
  `:text-align`, or nil when the column is not aligned. Takes a cell node, or
  a nextjournal-style node map carrying `:alignment` or a `:style` string."
  [node]
  (cond
    (instance? jotdown.tree.Node node)
    (when (= :cell (.kind ^jotdown.tree.Node node))
      (let [align (nth tree/aligns (.payload ^jotdown.tree.Node node))]
        (when (not= align :none)
          {:text-align (name align)})))

    (map? node)
    (cond
      (keyword? (:alignment node)) {:text-align (name (:alignment node))}
      (string? (get-in node [:attrs :style]))
      (let [[_ align] (re-matches #"^text-align:(.+)$" (get-in node [:attrs :style]))]
        (when align {:text-align align}))
      :else nil)

    :else nil))

(declare render-node into-markup)

(defn- wrap
  [tag attrs ctx ^jotdown.tree.Node node]
  (into-markup (if attrs [tag attrs] [tag]) ctx node))

(defn- plain-renderer
  [ctx ^jotdown.tree.Node node]
  (Splice. (into-markup [] (assoc ctx :tight false) node)))

(defn- document-renderer
  [ctx ^jotdown.tree.Node node]
  (into-markup [] (assoc ctx :tight false) node))

(defn- paragraph-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :p nil (assoc ctx :tight false) node))

(defn- heading-renderer
  [ctx ^jotdown.tree.Node node]
  (let [tag (nth [:h1 :h2 :h3 :h4 :h5 :h6] (dec (.payload node)))]
    (wrap tag nil (assoc ctx :tight false) node)))

(defn- quote-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :blockquote nil (assoc ctx :tight false) node))

(defn- list-renderer
  [ctx ^jotdown.tree.Node node]
  (let [payload (.payload node)
        ordered (not (zero? (bit-and payload 1)))
        tight (not (zero? (bit-and payload 2)))
        tag (if ordered :ol :ul)
        start (.start node)
        markup (if (and ordered (not= 1 start))
                 [tag {:start start}]
                 [tag])]
    (into-markup markup (assoc ctx :tight tight) node)))

(defn- item-renderer
  [ctx ^jotdown.tree.Node node]
  (let [payload (.payload node)
        markup (case payload
                 1 [:li [:input {:disabled true :type "checkbox"}] " "]
                 2 [:li [:input {:checked true :disabled true :type "checkbox"}] " "]
                 [:li])]
    (into-markup markup ctx node)))

(defn- code-block-renderer
  [_ctx ^jotdown.tree.Node node]
  (let [language (render/info-language node)
        code (if language
               [:code {:class (str "language-" language)} (.text node)]
               [:code (.text node)])]
    [:pre code]))

(defn- html-block-renderer
  [_ctx ^jotdown.tree.Node node]
  (render/trim-trailing-newlines (.text node)))

(defn- row-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :tr nil (assoc ctx :tight false) node))

(defn- cell-renderer
  [ctx ^jotdown.tree.Node node]
  (let [tag (if (:head ctx) :th :td)
        align (nth tree/aligns (.payload node))
        markup (if (= align :none) [tag] [tag {:align (name align)}])]
    (into-markup markup (assoc ctx :tight false) node)))

(defn- table-renderer
  [ctx ^jotdown.tree.Node node]
  (let [row-ctx (assoc ctx :tight false)
        render-row (fn [^jotdown.tree.Node row head?]
                     (render-node (assoc row-ctx :head head?) row))]
    (loop [row (.first-child node) heads [] bodies []]
      (if row
        (if (pos? (.payload row))
          (recur (.next row) (conj heads row) bodies)
          (recur (.next row) heads (conj bodies row)))
        (let [table [:table]
              table (if (seq heads)
                      (conj table (into [:thead]
                                        (mapv #(render-row % true) heads)))
                      table)
              table (if (seq bodies)
                      (conj table (into [:tbody]
                                        (mapv #(render-row % false) bodies)))
                      table)]
          table)))))

(defn- text-renderer
  [_ctx ^jotdown.tree.Node node]
  (.text node))

(defn- soft-break-renderer
  [_ctx _node]
  "\n")

(defn- hard-break-renderer
  [_ctx _node]
  [:br])

(defn- mark-renderer
  [tag ctx ^jotdown.tree.Node node]
  (wrap tag nil (assoc ctx :tight false) node))

(defn- emphasis-renderer [ctx node] (mark-renderer :em ctx node))
(defn- strong-renderer [ctx node] (mark-renderer :strong ctx node))
(defn- strike-renderer [ctx node] (mark-renderer :del ctx node))
(defn- code-renderer [ctx node] (mark-renderer :code ctx node))

(defn- link-renderer
  [ctx ^jotdown.tree.Node node]
  (let [dest (render/address (.dest node))
        title (.title node)
        attrs (if (str/blank? title)
                {:href dest}
                {:href dest :title title})]
    (wrap :a attrs (assoc ctx :tight false) node)))

(defn- image-renderer
  [_ctx ^jotdown.tree.Node node]
  (let [dest (render/address (.dest node))
        title (.title node)
        attrs (cond-> {:src dest :alt (render/plain-text node)}
                (not (str/blank? title)) (assoc :title title))]
    [:img attrs]))

(defn- html-renderer
  [_ctx ^jotdown.tree.Node node]
  (.text node))

(defn- math-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :span {:class "math"} (assoc ctx :tight false) node))

(defn- math-block-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :div {:class "math"} (assoc ctx :tight false) node))

(defn- footnote-ref-renderer
  [_ctx ^jotdown.tree.Node node]
  [:sup (str (.start node))])

(defn- footnotes-renderer
  [ctx ^jotdown.tree.Node node]
  (let [ol (into-markup [:ol] (assoc ctx :tight false) node)]
    [:section {:class "footnotes"} ol]))

(defn- footnote-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :li {:value (.start node)} (assoc ctx :tight false) node))

(defn- form-renderer
  [ctx ^jotdown.tree.Node node]
  (wrap :form {:kind (render/kind-debug node)} (assoc ctx :tight false) node))

(def default-hiccup-renderers
  "The default map of node kind to Hiccup renderer, for `->hiccup` and
  `jotdown.core/->hiccup`. A map passed to `->hiccup` is usually this one with
  some kinds replaced; missing kinds fall back to these. Nextjournal-style keys
  (`:doc`, `:em`, `:ruler`, `:blockquote`, `:bullet-list`, `:numbered-list`,
  `:monospace`, `:formula`, `:block-formula`, `:table-header`, `:table-data`,
  …) are also looked for in a custom map."
  {:document document-renderer
   :plain plain-renderer
   :paragraph paragraph-renderer
   :heading heading-renderer
   :rule (fn [_ctx _node] [:hr])
   :quote quote-renderer
   :list list-renderer
   :item item-renderer
   :code-block code-block-renderer
   :html-block html-block-renderer
   :table table-renderer
   :row row-renderer
   :cell cell-renderer
   :text text-renderer
   :soft-break soft-break-renderer
   :hard-break hard-break-renderer
   :emphasis emphasis-renderer
   :strong strong-renderer
   :strike strike-renderer
   :code code-renderer
   :link link-renderer
   :image image-renderer
   :html html-renderer
   :math math-renderer
   :math-block math-block-renderer
   :footnote-ref footnote-ref-renderer
   :footnotes footnotes-renderer
   :footnote footnote-renderer})

(defn into-markup
  "Append the rendered children of `node` to the Hiccup vector `markup`, using
  the renderer map in `ctx`. A leaf that has text of its own appends that text;
  a paragraph in a tight list is spliced into its parent."
  [markup ctx ^jotdown.tree.Node node]
  (let [k (.kind node)
        tight (case k
                :list (not (zero? (bit-and (.payload node) 2)))
                :item (:tight ctx)
                false)
        child-ctx (assoc ctx :parent node :tight tight)]
    (if-let [child (.first-child node)]
      (loop [child child out (vec markup)]
        (if child
          (recur (.next child) (append-value out (render-node child-ctx child)))
          out))
      (if (tree/own-text? k)
        (append-value (vec markup) (.text node))
        (vec markup)))))

(defn- renderer-key
  [node ctx]
  (let [k (.kind ^jotdown.tree.Node node)]
    (if (and (= k :paragraph) (:tight ctx)) :plain k)))

(defn- alias-keys
  "Names nextjournal/markdown gives the same node, tried in a custom renderer
  map before the node's own kind keyword."
  [node ctx]
  (let [^jotdown.tree.Node node node
        k (.kind node)]
    (case k
      :document [:doc]
      :rule [:ruler]
      :quote [:blockquote]
      :emphasis [:em]
      :strike [:strikethrough]
      :soft-break [:softbreak]
      :hard-break [:hardbreak]
      :math [:formula]
      :math-block [:block-formula]
      :html [:html-inline]
      :code [:monospace]
      :list (if (not (zero? (bit-and (.payload node) 1)))
              [:numbered-list]
              [:bullet-list])
      :row [:table-row]
      :cell (if (:head ctx) [:table-header] [:table-data])
      [])))

(defn- render-default
  "Render `node` with the default renderer for its kind, whatever `ctx`'s
  renderer map says. What `(:default ctx)` calls."
  [ctx ^jotdown.tree.Node node]
  (let [f (get default-hiccup-renderers (renderer-key node ctx))]
    (if f
      (f ctx node)
      (form-renderer ctx node))))

(defn render-node
  "Render `node` with the renderer map in `ctx` (`:renderers`); a kind with no
  renderer of its own is written as the generic `:form` element the default
  renderers give the forms of a reply. The context carries `:default`, a
  function of `(ctx node)` that calls the default renderer for a node, so a
  custom renderer can wrap the default one."
  [ctx ^jotdown.tree.Node node]
  (let [renderers (:renderers ctx)
        aliases (alias-keys node ctx)
        key (renderer-key node ctx)
        f (or (some #(when-let [f (get renderers %)] f) aliases)
              (get renderers key)
              (get default-hiccup-renderers key))]
    (if f
      (f ctx node)
      (form-renderer ctx node))))

(defn ->hiccup
  "Render `node` (a `Node`, or a `Document`'s root) to Hiccup data with
  `renderers` (defaulting to `default-hiccup-renderers`). A custom renderer
  gets a context with `:renderers`, `:parent`, `:tight`, and `:default` (a
  function of `(ctx node)` that renders a node with its default renderer)."
  ([node] (->hiccup default-hiccup-renderers node))
  ([renderers node]
   (let [root (if (instance? jotdown.tree.Document node)
                (tree/root node)
                node)]
     (render-node {:renderers renderers
                   :default render-default
                   :parent nil
                   :tight false}
                  root))))
