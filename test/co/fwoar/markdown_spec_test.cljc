(ns co.fwoar.markdown-spec-test
  "co.fwoar.markdown against the specifications: every example of CommonMark 0.31.2
  with the engine's own dialect, and the examples of GitHub's extensions with
  co.fwoar.markdown.gfm (libs/markdown/test/spec/, where the files' sources are noted).

  The examples not passed yet are listed in libs/markdown/test/spec/expected-failures.edn.
  A test here fails when an example outside the list fails — a regression — and
  when a listed one passes, so the list cannot go stale.

  Runs on the JVM and on node: the same examples, the same expectations."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            #?(:clj [clojure.data.json :as json])
            #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            [co.fwoar.markdown :as md]
            [co.fwoar.markdown.gfm :as gfm]))

(def ^:private spec-dir
  "Where the specifications' examples are: test/spec/ of this library, as seen
  from the library's own directory or from a project that keeps it under libs/."
  (let [there? (fn [dir] #?(:clj (.isDirectory (java.io.File. ^String dir))
                            :cljs (.existsSync (js/require "fs") dir)))]
    (or (first (filter there? ["test/spec/" "libs/markdown/test/spec/"])) "test/spec/")))

(defn- read-file [path]
  #?(:clj (slurp path :encoding "UTF-8")
     :cljs (.readFileSync (js/require "fs") path "utf8")))

(defn- examples [file]
  (let [text (read-file (str spec-dir file))]
    #?(:clj (json/read-str text)
       :cljs (js->clj (js/JSON.parse text)))))

(defn normal
  "HTML as the comparison sees it: void tags written one way, and no line
  breaks beside block tags (the specification's own normalizer does the same;
  line breaks inside text and code are kept)."
  [html]
  (-> html
      (str/replace #" ?/>" ">")
      (str/replace #"\n*(</?(?:p|h[1-6]|ul|ol|li|blockquote|pre|hr|table|thead|tbody|tr|th|td|div|section)(?: [^>]*)?>)\n*" "$1")
      str/trim))

(defn- failing
  "The numbers of the examples `draw` (Markdown -> HTML) does not reproduce."
  [file draw]
  (set (for [e (examples file)
             :when (not= (normal (try (draw (get e "markdown"))
                                      (catch #?(:clj Throwable :cljs :default) _ "threw")))
                         (normal (get e "html")))]
         (get e "example"))))

(def ^:private expected (edn/read-string (read-file (str spec-dir "expected-failures.edn"))))

(defn- check [what file draw listed]
  (let [fails  (failing file draw)
        listed (set listed)]
    (is (= [] (sort (remove listed fails)))
        (str what ": examples that fail and are not in expected-failures.edn"))
    (is (= [] (sort (remove fails listed)))
        (str what ": examples listed in expected-failures.edn that now pass — take them off the list"))))

(deftest commonmark
  (is (= 652 (count (examples "commonmark-0.31.2.json"))))
  (check "CommonMark 0.31.2" "commonmark-0.31.2.json" #(md/html (md/parse %)) (:commonmark expected)))

(deftest github-extensions
  (check "GFM 0.29 extensions" "gfm-0.29.json" #(gfm/html (gfm/parse %)) (:gfm expected)))
