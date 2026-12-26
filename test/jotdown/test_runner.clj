(ns jotdown.test-runner
  "Runs every namespace under `test/` whose name ends in `-test`.

  Options narrow the run: `-n NS` (repeatable), `-r REGEX` on namespace names,
  `-v NS/VAR` (repeatable), `-e KEYWORD` to skip namespaces whose tests carry it."
  (:require [clojure.string :as str]
            [clojure.test :as t])
  (:import [java.io File]))

(defn- test-namespaces
  "The namespaces of every `*_test.clj` under `dir`, as symbols."
  [dir]
  (let [root (File. dir)
        prefix (count (str root File/separator))]
    (into []
          (comp (filter #(.isFile ^File %))
                (map #(.getPath ^File %))
                (filter #(.endsWith ^String % "_test.clj"))
                (map (fn [path]
                       (let [rel (subs path prefix)]
                         (-> rel
                             (subs 0 (- (count rel) 4))
                             (str/replace File/separator ".")
                             (str/replace "_" "-")
                             symbol)))))
          (file-seq root))))

(defn- parse-args
  [args]
  (loop [args args opts {:namespaces [] :vars []}]
    (if (empty? args)
      opts
      (let [[flag value & rest] args]
        (case flag
          "-n" (recur rest (update opts :namespaces conj (symbol value)))
          "-v" (recur rest (update opts :vars conj (symbol value)))
          "-r" (recur rest (assoc opts :regex (re-pattern value)))
          (throw (IllegalArgumentException. (str "unknown option " flag))))))))

(defn -main [& args]
  (let [{:keys [namespaces vars regex]} (parse-args args)
        found (or (seq namespaces)
                  (->> (test-namespaces "test")
                       (filter #(or (nil? regex) (re-find regex (str %))))))
        _ (run! require found)
        summary (if (seq vars)
                  (let [rc (ref t/*initial-report-counters*)]
                    (binding [t/*report-counters* rc]
                      (t/test-vars (map resolve vars)))
                    @rc)
                  (reduce (fn [acc ns]
                            (merge-with + acc (select-keys (t/run-tests ns) [:test :pass :fail :error])))
                          {:test 0 :pass 0 :fail 0 :error 0}
                          found))
        {:keys [fail error]} summary]
    (println)
    (println (format "Ran %d namespaces: %d tests, %d assertions, %d failures, %d errors."
                     (count found) (:test summary)
                     (+ (:pass summary) (:fail summary) (:error summary))
                     fail error))
    (System/exit (if (zero? (+ fail error)) 0 1))))
