(ns test.runner
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :as t]
   [clojure.tools.reader :as reader]
   [clojure.tools.reader.reader-types :as reader-types]))

(def ^:private root "src/test")

;; this runner, by its path relative to the repo root
(def ^:private self "src/test/runner.clj")

(defn- rel-path
  "f's path relative to the repo root (the working directory), with / separators"
  [^java.io.File f]
  (-> (.relativize (.toAbsolutePath (.toPath (io/file "")))
                   (.toAbsolutePath (.toPath f)))
      (str)
      (str/replace java.io.File/separator "/")))

(defn- source-file?
  [^java.io.File f]
  (and (.isFile f)
       (some #(str/ends-with? (.getName f) %) [".cljc" ".clj"])
       (not= self (rel-path f))))

(defn- file->ns
  "src/test/a_b/c_d.cljc gives test.a-b.c-d"
  [^java.io.File f]
  (-> (rel-path f)
      (subs (inc (count root)))
      (str/replace #"\.cljc?$" "")
      (str/replace "/" ".")
      (str/replace "_" "-")
      (->> (str "test."))
      (symbol)))

(defn- test-files
  "every test source under src/test, sorted by path, except this runner"
  []
  (->> (file-seq (io/file root))
       (filter source-file?)
       (sort-by rel-path)))

(defn test-namespaces
  "every test namespace under src/test, sorted, except this runner"
  []
  (sort (map file->ns (test-files))))

(defn- first-form
  "the file's first form in the reader view of platform (:clj or :cljs), read
  without loading it, or ::eof; unknown tags such as #js read as data.
  tools.reader, as the cljs compiler uses, since clojure.core/read always adds
  :clj to the features and so gives the :clj view for #{:cljs}"
  [^java.io.File f platform]
  (with-open [r (java.io.PushbackReader. (io/reader f))]
    (binding [reader/*read-eval* false
              reader/*default-data-reader-fn* tagged-literal]
      (reader/read {:eof ::eof :read-cond :allow :features #{platform}}
                   (reader-types/indexing-push-back-reader r)))))

(defn- platforms
  "the reader views a test file has: .cljc both, .clj only :clj"
  [^java.io.File f]
  (if (str/ends-with? (.getName f) ".cljc")
    [:clj :cljs]
    [:clj]))

(defn- view-problem
  "nil when f's platform view starts with an ns form named for its path, else
  a message naming the file and platform"
  [^java.io.File f platform]
  (let [expected (file->ns f)
        where (str (rel-path f) " (" platform ")")
        form (try
               (first-form f platform)
               (catch Exception e
                 (ex-info "unreadable" {:message (ex-message e)})))]
    (cond
      (instance? clojure.lang.ExceptionInfo form)
      (str where ": cannot read its first form: " (:message (ex-data form)))

      (not (and (seq? form) (= 'ns (first form))))
      (str where ": does not start with an ns form; expected (ns " expected ")")

      (not= expected (second form))
      (str where ": declares ns " (second form) "; expected " expected))))

(defn- ns-problems
  "a message per reader view of f that lacks an ns form named for its path"
  [^java.io.File f]
  (keep #(view-problem f %) (platforms f)))

(defn check
  "prints a line per test file reader view whose ns form is missing or does
  not match its path; true when there is none"
  []
  (let [problems (mapcat ns-problems (test-files))]
    (doseq [p problems]
      (binding [*out* *err*]
        (println "test.runner:" p)))
    (empty? problems)))

(defn- exit
  [code]
  (shutdown-agents)
  (System/exit code))

(defn -main
  "with --check, only checks every test file's ns form; else checks, then runs
  every test namespace"
  [& args]
  (cond
    (not (check)) (exit 1)
    (= ["--check"] args) (exit 0)
    :else
    (let [nses (test-namespaces)]
      (apply require nses)
      (let [{:keys [fail error]} (apply t/run-tests nses)]
        (exit (if (zero? (+ fail error)) 0 1))))))
