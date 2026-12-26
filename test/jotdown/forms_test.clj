(ns jotdown.forms-test
  (:refer-clojure :exclude [read])
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [jotdown.core :as fd]
            [jotdown.forms :as forms]
            [jotdown.testing :refer [outline]]
            [jotdown.testing.spec :as spec]))

(defn- markers
  "The markers of the forms spec's table, by name, each with the form it makes."
  []
  (into []
        (keep (fn [line]
                (when-let [rest (some->> line (re-find #"^\| `\[!([^\]]+)\]` \| ([^ |]+)"))]
                  [(nth rest 1) (nth rest 2)])))
        (str/split-lines spec/forms)))

(defn- items
  "How many items the list a form took holds."
  [node]
  (count (fd/children (first (filter #(= :list (fd/kind %)) (fd/children node))))))

(defn- indent-of [depth] (str/join (repeat (* 2 depth) " ")))

(defn- forms-in
  [node depth ^StringBuilder out]
  (doseq [child (fd/children node)]
    (if-not (fd/form? child)
      (forms-in child depth out)
      (let [kind (fd/kind child)
            name (if (= :callout kind) (str "callout " (name (fd/callout child))) (name kind))]
        (.append out (str (indent-of depth) name))
        (when-not (str/blank? (fd/title child))
          (.append out (str " \"" (fd/title child) "\"")))
        (when (#{:steps :stats :pros :cons :sources} kind)
          (.append out (str " " (items child))))
        (.append out "\n")
        (forms-in child (inc depth) out)))))

(defn- forms-of
  "The forms `doc` holds, one a line, as the forms spec prints them."
  [doc]
  (let [out (StringBuilder.)]
    (forms-in (fd/root doc) 0 out)
    (if (zero? (.length out)) "(none)\n" (.toString out))))

(defn- read
  [text]
  (outline (fd/parse text)))

(deftest a-callout-is-a-quote-that-opens-with-its-marker
  (is (= "warning<Downtime>(p(\"The migration locks the table.\"))"
         (read "> [!WARNING] Downtime\n> The migration locks the table.\n")))
  (is (= "tip(p(\"Run it at night.\"))" (read "> [!tip]\n> Run it at night.\n")))
  (is (= "note" (read "> [!NOTE]\n"))))

(deftest formatting-on-a-callouts-line-is-its-text-not-a-title
  (is (= "note(p(b(\"Do not\") \" run it twice.\"))"
         (read "> [!NOTE] **Do not** run it twice.\n"))))

(deftest an-unknown-marker-and-a-marker-past-the-first-line-stay-a-quote
  (is (= "quote(p(\"[!FOO]\" br \"text\"))" (read "> [!FOO]\n> text\n")))
  (is (= "quote(p(\"text\" br \"[!NOTE]\"))" (read "> text\n> [!NOTE]\n")))
  (is (= "p(\"[!NOTE] text\")" (read "[!NOTE] text\n"))))

(deftest steps-take-the-one-list-after-the-marker
  (let [unquoted "> [!STEPS] Recovery\n1. **Rest**\n2. **Walk**\n\nAfter.\n"
        quoted "> [!STEPS] Recovery\n> 1. **Rest**\n> 2. **Walk**\n\nAfter.\n"]
    (is (= "steps<Recovery>(ol(li(p(b(\"Rest\"))) li(p(b(\"Walk\"))))) p(\"After.\")"
           (read unquoted)))
    (is (= (read unquoted) (read quoted)))))

(deftest a-blank-line-may-part-the-marker-from-its-list
  (is (= "stats(ul(li(p(b(\"3x\") \" faster\"))))"
         (read "> [!STATS]\n\n- **3x** faster\n"))))

(deftest a-form-with-no-list-stays-the-quote-it-was-written-as
  (is (= "quote(p(\"[!STEPS]\")) p(\"Just text.\")" (read "> [!STEPS]\n\nJust text.\n")))
  (is (= "quote(p(\"[!PROS]\" br \"words\"))" (read "> [!PROS]\n> words\n")))
  (is (= "quote(p(\"[!TABS]\")) ul(li(p(\"a\")))" (read "> [!TABS]\n\n- a\n"))))

(deftest pros-cons-and-sources-are-lists-with-a-title
  (is (= "pros(ul(li(p(\"typed\")))) cons<Costs>(ul(li(p(\"a build step\"))))"
         (read "> [!PROS]\n- typed\n\n> [!CONS] Costs\n- a build step\n")))
  (is (= "sources(ul(li(p(a[https://bun.sh/docs](\"Bundler\") \" - notes\"))))"
         (read "> [!SOURCES]\n- [Bundler](https://bun.sh/docs) - notes\n"))))

(deftest details-fold-what-is-quoted-with-them-and-nothing-after
  (is (= "details<Timings>(p(\"first\")) ul(li(p(\"after\")))"
         (read "> [!DETAILS] Timings\n> first\n\n- after\n"))))

(deftest tabs-are-the-sections-after-the-marker-up-to-a-rule
  (let [text (str "> [!TABS]\n#### macOS\n\n```sh\nbrew install llx\n```\n\n"
                  "#### **Linux** `arm64`\n\ncurl\n\n##### Deeper\n\n---\n\nBoth.\n")]
    (is (= (str "tabs(tab<macOS>(pre[sh]\"brew install llx\\n\") "
                "tab<Linux arm64>(p(\"curl\") h5(\"Deeper\"))) p(\"Both.\")")
           (read text)))))

(deftest tabs-end-at-a-shallower-heading-and-may-be-quoted
  (is (= "tabs(tab<A>(p(\"one\")) tab<B>(p(\"two\"))) h2(\"Next\") p(\"rest\")"
         (read "> [!TABS]\n### A\none\n### B\ntwo\n## Next\nrest\n")))
  (is (= "tabs(tab<A>(p(\"one\")) tab<B>(p(\"two\"))) p(\"rest\")"
         (read "> [!TABS]\n> ### A\n> one\n> ### B\n> two\n\nrest\n"))))

(deftest a-marker-in-a-tab-takes-what-is-in-that-tab
  ;; Two sets of variants with no rule between them, as a model writes them: the
  ;; heading after the second marker opens the next tab of the first.
  (is (= "tabs(tab<A>(p(\"one\") quote(p(\"[!TABS] Use\"))) tab<B>(p(\"two\")))"
         (read "> [!TABS]\n#### A\none\n\n> [!TABS] Use\n#### B\ntwo\n")))
  (is (= "tabs(tab<A>(quote(p(\"[!TABS]\")))) h3(\"B\") p(\"two\")"
         (read "> [!TABS]\n#### A\n> [!TABS]\n### B\ntwo\n")))
  (is (= "tabs(tab<A>(tabs(tab<B>(p(\"two\")))) tab<C>)"
         (read "> [!TABS]\n## A\n> [!TABS]\n### B\ntwo\n## C\n"))))

(deftest forms-nest-and-other-dialects-leave-them-quotes
  (is (= "tabs(tab<A>(pros(ul(li(p(\"good\"))))))"
         (read "> [!TABS]\n#### A\n> [!PROS]\n- good\n")))
  (is (= "quote(p(\"[!NOTE]\" br \"text\"))"
         (outline (fd/parse-as "> [!NOTE]\n> text\n" :github)))))

(deftest tasks-tables-and-strikes-are-read-as-github-writes-them
  (is (= "ul(li[Done](p(\"done\")) li[Todo](p(\"todo\")) li(p(\"[no] box\")))"
         (read "- [x] done\n- [ ] todo\n- [no] box\n")))
  (is (= (str "table(row { head: true }(cell(none)(\"a\") cell(center)(\"b\")) "
              "row { head: false }(cell(none)(\"1\") cell(center)(code\"x|y\")) "
              "row { head: false }(cell(none)(\"only\") cell(center)))")
         (read "| a | b |\n|---|:-:|\n| 1 | `x\\|y` |\n| only |\n")))
  (is (= "p(strike(\"gone\") \" and \" strike(\"one\"))" (read "~~gone~~ and ~one~\n"))))

(deftest no-marker-is-longer-than-the-longest-looked-for
  (is (= (apply max (map (fn [[name _ _]] (count name)) forms/forms))
         forms/longest)))

(deftest the-markers-read-are-the-specifications
  (let [read (mapv (fn [[marker tag _]]
                     [marker (if (= :callout tag) "callout" (name tag))])
                   forms/forms)]
    (is (= read (markers)) "forms.clj's forms against the forms spec's table")))

(deftest every-case-of-the-forms-reads-as-the-specification-says
  (let [cases (spec/examples spec/forms false)]
    (is (>= (count cases) 15) (str "found only " (count cases) " cases"))
    (let [failed (into []
                       (keep (fn [{:keys [number section markdown html]}]
                               (let [got (forms-of (fd/parse markdown))]
                                 (when (not= got html)
                                   (str "# " number " " section "\n" markdown
                                        "\n  expected " (pr-str html) "\n  got      " (pr-str got))))))
                       cases)]
      (is (empty? failed)
          (str (count failed) " failed:\n" (str/join "\n" failed))))))
