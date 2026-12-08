(ns co.fwoar.markdown.gfm
  "GitHub Flavored Markdown, as constructs on the engine (co.fwoar.markdown): tables,
  strikethrough, autolinks written bare, task list items, and the filter on raw
  HTML. `dialect` is CommonMark with them; `html-opts` is what drawing it needs.

  Each is added through the engine's protocol and nothing else — the same way a
  plugin adds a construct of its own."
  (:require [clojure.string :as str]
            [co.fwoar.markdown :as md]
            [co.fwoar.peg :as peg]))

;; ------------------------------------------------------------------ grammar

(def ^:private alnum [:in ["A" "Z"] ["a" "z"] ["0" "9"]])

(def ^:private grammar
  "What GitHub's constructs look like (co.fwoar.peg)."
  (peg/grammar
   {:sp [:in " \t"]
    ;; a table's second line: a run of hyphens for each column, colons saying how it aligns
    :delim-cell  [:cat [:* :sp] [:? ":"] [:+ "-"] [:? ":"] [:* :sp]]
    :table-delim [:cat [:repeat " " 0 3] [:? "|"] :delim-cell [:* [:cat "|" :delim-cell]] [:? "|"] [:* :sp] :end]
    ;; an address written bare
    :bare-url    [:cat [:alt [:cat "http" [:? "s"] "://"] "ftp://" "www."] [:+ [:not-in " \t\n\r\f<"]]]
    :email-label [:+ [:alt alnum [:in "_-"]]]
    :bare-email  [:cat [:+ [:alt alnum [:in "._+-"]]] "@" :email-label [:+ [:cat "." :email-label]]]
    ;; what a bare e-mail address may not directly follow
    :email-stop  [:alt alnum [:in "._+@/:-"]]
    ;; a URL's host, after its scheme
    :host        [:cat [:? [:cat [:+ [:in ["a" "z"]]] "://"]] [:as :host [:* [:not-in "/?#"]]]]
    ;; a list item's text that begins as a task
    :task        [:cat "[" [:as :mark [:in " xX"]] "]" [:+ :sp] [:as :rest [:* :any]] :end]
    ;; a tag GitHub does not let through: its name, when a tag's name ends there
    :filtered    [:cat "<" [:as :tag [:cat [:? "/"]
                                      [:alt [:ci "title"] [:ci "textarea"] [:ci "style"] [:ci "xmp"] [:ci "iframe"]
                                            [:ci "noembed"] [:ci "noframes"] [:ci "script"] [:ci "plaintext"]]]]
                  [:& [:alt [:in " \t\n\r\f>/"] :end]]]}))

;; -------------------------------------------------------------------- tables

(defn split-row
  "A table row's cells: split on every pipe that is not escaped (a code span
  does not protect one), the outer pipes dropped."
  [line]
  (let [s (md/trim line)
        s (if (str/starts-with? s "|") (subs s 1) s)
        s (if (and (str/ends-with? s "|") (not (str/ends-with? s "\\|"))) (subs s 0 (dec (count s))) s)]
    (loop [i 0 cur "" cells []]
      (if (>= i (count s))
        (mapv md/trim (conj cells cur))
        (let [c (nth s i)]
          (cond
            (and (= c \\) (< (inc i) (count s)) (= (nth s (inc i)) \|)) (recur (+ i 2) (str cur "|") cells)
            (= c \|) (recur (inc i) "" (conj cells cur))
            :else (recur (inc i) (str cur c) cells)))))))

(defn- table-head
  "The header and alignments of a table beginning at line i, or nil."
  [lines i]
  (let [header (nth lines i)
        delim  (when (< (inc i) (count lines)) (nth lines (inc i)))]
    (when (and delim (str/includes? header "|") (peg/match grammar :table-delim delim) (str/includes? delim "-")
               (< (md/indent-of header) 4))
      (let [heads  (split-row header)
            aligns (mapv (fn [c] (let [c (md/trim c)]
                                   (cond (and (str/starts-with? c ":") (str/ends-with? c ":")) "center"
                                         (str/starts-with? c ":") "left"
                                         (str/ends-with? c ":") "right"
                                         :else nil)))
                         (split-row delim))]
        (when (= (count heads) (count aligns)) [heads aligns])))))

(defmethod md/block :table [_ lines i ctx]
  (when-let [[heads aligns] (table-head lines i)]
    (let [end  (loop [j (+ i 2)]
                 (if (and (< j (count lines)) (not (md/interrupts-paragraph? lines j ctx)))
                   (recur (inc j)) j))
          cell (fn [tag idx text]
                 (into [tag (cond-> {} (nth aligns idx nil) (assoc :align (nth aligns idx)))]
                       (md/parse-inline text ctx)))
          rows (for [j (range (+ i 2) end)]
                 (let [cells (split-row (nth lines j))]
                   (into [:tr {}] (for [idx (range (count heads))] (cell :td idx (nth cells idx ""))))))]
      [end (cond-> [:table {:align aligns}
                    [:thead {} (into [:tr {}] (map-indexed (fn [idx h] (cell :th idx h)) heads))]]
             (seq rows) (conj (into [:tbody {}] rows)))])))
(defmethod md/interrupts? :table [_ lines i _] (boolean (table-head lines i)))

(defmethod md/draw :table [opts node] (str "<table>\n" (md/inner-html opts node) "</table>\n"))
(defmethod md/draw :thead [opts node] (str "<thead>\n" (md/inner-html opts node) "</thead>\n"))
(defmethod md/draw :tbody [opts node] (str "<tbody>\n" (md/inner-html opts node) "</tbody>\n"))
(defmethod md/draw :tr [opts node] (str "<tr>\n" (md/inner-html opts node) "</tr>\n"))
(defn- cell-html [opts [tag attrs :as node]]
  (str "<" (name tag) (when (:align attrs) (str " align=\"" (:align attrs) "\"")) ">"
       (md/inner-html opts node) "</" (name tag) ">\n"))
(defmethod md/draw :th [opts node] (cell-html opts node))
(defmethod md/draw :td [opts node] (cell-html opts node))

;; ------------------------------------------------------------- strikethrough

(defmethod md/starts :strikethrough [_] "~")
(defmethod md/inline :strikethrough [_ s i _] (md/delimiter-run s i :strikethrough))
(defmethod md/pair :strikethrough [_ o c]
  ;; one or two tildes, the same number on both sides
  (when (and (= (:n o) (:n c)) (<= (:n o) 2)) {:use (:n o) :tag :del}))
(defmethod md/draw :del [opts node] (str "<del>" (md/inner-html opts node) "</del>"))

;; ----------------------------------------------------------------- autolinks

(defn- trailing-entity
  "How long an entity (&name;) at the end of a text is, or nil."
  [u]
  (let [n (count u)]
    (when (and (pos? n) (= (nth u (dec n)) \;))
      (let [j (loop [j (dec n)] (if (and (pos? j) (peg/match grammar :email-label u (dec j))
                                         (not (contains? #{\_ \-} (nth u (dec j)))))
                                  (recur (dec j)) j))]
        (when (and (< j (dec n)) (pos? j) (= (nth u (dec j)) \&))
          (- n (dec j)))))))

(defn- labels
  "A host's labels: the text between its dots (nothing after a last dot)."
  [host]
  (loop [i 0 from 0 out []]
    (cond
      (>= i (count host)) (let [out (conj out (subs host from))]
                            (loop [out out] (if (and (seq out) (= "" (peek out))) (recur (pop out)) out)))
      (= (nth host i) \.) (recur (inc i) (inc i) (conj out (subs host from i)))
      :else (recur (inc i) from out))))

(defn- trim-url
  "A bare URL without the punctuation that ends a sentence, an unbalanced `)`,
  or a trailing entity."
  [u]
  (loop [u u]
    (let [c (last u)]
      (cond
        (and c (str/includes? "?!.,:*_~'\"" (str c))) (recur (subs u 0 (dec (count u))))
        (and (= c \)) (> (count (filter #(= % \)) u)) (count (filter #(= % \() u))))
        (recur (subs u 0 (dec (count u))))
        ;; an entity at the end goes whole; a lone `;` ends a clause, as the viewer's
        ;; marked has always read it ("…/tensor2tensor"; the code)
        (= c \;) (if-let [n (trailing-entity u)]
                   (recur (subs u 0 (- (count u) n)))
                   (recur (subs u 0 (dec (count u)))))
        :else u))))

(defn- link-start?
  "May a bare link begin after this character? At the start, after whitespace,
  or after one of * _ ~ (."
  [prev]
  (or (nil? prev) (md/space? prev) (str/includes? "*_~(" (str prev))))

(defmethod md/starts :bare-url [_] "hfwHFW")
;; (as `link-start?`: the engine does not try the method elsewhere)
(defmethod md/after :bare-url [_] {:only " \t\n\r\u00a0*_~("})
(defmethod md/inline :bare-url [_ s i ctx]
  (when (and (not (:in-link? ctx)) (link-start? (when (pos? i) (nth s (dec i)))))
    (when-let [{:keys [end]} (peg/match grammar :bare-url s i)]
      (let [url  (trim-url (subs s i end))
            www? (str/starts-with? (str/lower-case url) "www.")
            host (:host (:caps (peg/match grammar :host (str/lower-case url))))]
        ;; a valid domain: no underscore in its last two labels, and, for www., a dot
        ;; after it (a scheme may be followed by a bare host: http://localhost:5173)
        (when (and (or (not www?) (str/includes? (subs host 4) "."))
                   (seq host)
                   (not (some #(str/includes? % "_") (take-last 2 (labels host)))))
          [(+ i (count url)) [:a {:href (md/encode-url (if www? (str "http://" url) url))} url]])))))

(defmethod md/starts :bare-email [_] "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
;; (as :email-stop, which the method asks of the grammar: not inside a word)
(defmethod md/after :bare-email [_] {:not "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._+@/:-"})
;; (what the rule cannot match without, from the rule: an "@" and a ".")
(defmethod md/needs :bare-email [_] (peg/needs grammar :bare-email))
(defmethod md/inline :bare-email [_ s i ctx]
  (when (and (not (:in-link? ctx))
             (let [prev (when (pos? i) (nth s (dec i)))]
               (or (nil? prev) (not (peg/match grammar :email-stop s (dec i))))))
    (when-let [{:keys [end]} (peg/match grammar :bare-email s i)]
      (let [addr (subs s i end)
            end  (last addr)]
        (when-not (contains? #{\- \_} end)
          [(+ i (count addr)) [:a {:href (str "mailto:" addr)} addr]])))))

;; ----------------------------------------------------------- task list items

(defn- task-item
  "A list item whose text begins with [ ] or [x], as a task: the mark becomes a
  :task node."
  [[_ attrs & blocks :as item]]
  (let [[tag pattrs & kids] (first blocks)
        head (first kids)]
    (if-let [{:keys [mark rest]} (and (= :p tag) (string? head) (:caps (peg/match grammar :task head)))]
      (into [:li attrs
             (into [:p pattrs [:task {:checked (not= mark " ")}] (str " " rest)] (drop 1 kids))]
            (drop 1 blocks))
      item)))

(defmethod md/complete :task-items [_ tree _]
  ((fn walk [node]
     (if-not (vector? node)
       node
       (let [node (if (= :li (first node)) (task-item node) node)]
         (into [(first node) (second node)] (map walk (drop 2 node))))))
   tree))

(defmethod md/draw :task [_ [_ {:keys [checked]}]]
  (str "<input type=\"checkbox\"" (when checked " checked=\"\"") " disabled=\"\">"))
(defmethod md/text :task [_] "")

;; ------------------------------------------------------ the filter on raw HTML

(defn tagfilter
  "Raw HTML with the tags GitHub disallows made text: their `<` is escaped."
  [raw]
  (peg/replace grammar :filtered raw (fn [{:keys [caps]}] (str "&lt;" (:tag caps)))))

;; ------------------------------------------------------------------- dialect

(def dialect
  "CommonMark with GitHub's extensions."
  (md/extend-dialect md/commonmark
                     {:blocks   {:before :paragraph :add [:table]}
                      :inlines  [:strikethrough :bare-url :bare-email]
                      :complete [:task-items]
                      :namespaces ['co.fwoar.markdown.gfm]}))

(def html-opts
  "What drawing this dialect needs beyond the tree."
  {:raw-filter tagfilter})

(defn parse [text] (md/parse text dialect))
(defn html
  ([tree] (html tree nil))
  ([tree opts] (md/html tree (merge html-opts opts))))
