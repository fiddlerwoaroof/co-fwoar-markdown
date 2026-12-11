(ns co.fwoar.markdown
  "A Markdown engine: one piece of portable code, so the server and the browser
  parse and draw alike, and a protocol by which a dialect is built out of
  constructs — CommonMark's here, GitHub's in co.fwoar.markdown.gfm, this wiki's own
  (wikilinks, annotation markers, footnotes, math) in wiki.markdown.wiki. A
  construct added by a plugin is added the same way.

    (parse text dialect) -> the tree: [:doc attrs block ...]
    (html tree opts)     -> HTML

  A node is `[tag attrs child ...]`, hiccup-style; a child is a node or a string
  (text, not yet escaped).

  ## The protocol

  A *dialect* is data — which constructs are on, in the order they are tried:

    {:blocks [kind ...] :inlines [kind ...] :prepare [kind ...]
     :complete [kind ...] :finish [kind ...] :languages [name ...]
     :namespaces [the namespaces that define its constructs, beyond this one]}

  and a construct is a keyword with methods on these multimethods:

    block        (kind lines i ctx) -> [next-i node] when a block of this kind
                 begins at line i (node nil: the lines are used up, nothing drawn)
    interrupts?  (kind lines i ctx) -> may line i, beginning such a block, end a
                 paragraph it follows directly? (default no)
    inline       (kind s i ctx) -> [next-i item] when an inline of this kind
                 begins at position i of s; an item is a string, a node, or a
                 delimiter run {:d char :n count :open? :close? :rule kind}
    starts       (kind) -> the characters such an inline can begin with, as a
                 string (default nil: any — the method is then tried everywhere)
    after        (kind) -> the characters such an inline may directly follow
                 ({:only chars}) or may not ({:not chars}); default nil: any
    pair         (rule opener closer) -> {:use n :tag t} when two delimiter runs
                 make a node (emphasis; strikethrough), else nil
    prepare      (kind state) -> state: a pass over the document's lines before
                 its blocks are read ({:lines :ctx}); takes definitions out
    complete     (kind tree ctx) -> tree: a pass over the finished tree
    draw         (opts node) -> HTML, by the node's tag (default: its children)
    text         (node) -> its text without markup, by tag (default: children's)
    code-block   (opts language code info) -> HTML for a fenced code block, by
                 its language (the first word of its info string), for the
                 languages the dialect turns on (:languages); every other
                 block, and any block where the method declines with nil, is
                 a <pre>
    drawing      (kind tree opts) -> opts: before the tree is drawn
    append       (kind tree opts) -> HTML drawn after the body

  `ctx` is {:dialect :refs (link reference definitions) …}, with whatever the
  prepare passes added. `extend-dialect` adds constructs to a dialect.

  ## What it promises

  libs/markdown/test/co/fwoar/markdown_spec_test.cljc runs the CommonMark specification's examples
  (and GitHub's, for co.fwoar.markdown.gfm); libs/markdown/test/spec/expected-failures.edn
  lists the ones not yet passed — entity decoding, some of the rules for link
  reference definitions and HTML blocks. Everything here is a pure function of
  the text. What a line or a span looks like is said in a grammar (`grammar`
  below: co.fwoar.peg, patterns as data matched at an index), not in regular
  expressions, so nothing here can read differently on the JVM and in
  JavaScript."
  (:require [clojure.string :as str]
            [clojure.pprint :as pp]
            [co.fwoar.peg :as peg]))

;; ----------------------------------------------------------------- protocol

(comment
  ;; evaluate this `do` block to clear the multimethods so they
  ;; can be redefined
  (do
    (def block nil)
    (def interrupts? nil)
    (def inline nil)
    (def starts nil)
    (def after nil)
    (def pair nil)
    (def prepare nil)
    (def complete nil)
    (def draw nil)
    (def text nil)
    (def drawing nil)
    (def append nil)
    (def code-block nil))
  )

(defmulti block
  "Read a block of this kind beginning at line `i` of `lines` -> [next-i node],
  or nil when no such block begins there. A nil node uses the lines up and draws
  nothing. Tried, for each line that begins a block, in the order of the
  dialect's :blocks; the last (:paragraph) takes whatever nothing else did.
  Dispatches on `kind`."
  (fn [kind _lines _i _ctx] kind))

(defmulti interrupts?
  "May line `i`, beginning a block of this kind, end a paragraph it follows
  directly, with no blank line between? Asked of every kind in the dialect's
  :blocks at each line of a paragraph. Dispatches on `kind`; no by default."
  (fn [kind _lines _i _ctx] kind))
(defmethod interrupts? :default [_ _ _ _] false)

(defmulti inline
  "Read an inline of this kind beginning at position `i` of the text `s` ->
  [next-i item], or nil. An item is a string (text), a node, or a delimiter run
  — {:d char :n count :open? :close? :rule kind}, as `delimiter-run` makes —
  which `pair` later matches with another. Tried at each character a kind's
  `starts` allows, in the order of the dialect's :inlines. Dispatches on `kind`."
  (fn [kind _s _i _ctx] kind))

(defmulti starts
  "The characters an inline of this kind can begin with, as a string: its
  `inline` method is tried only at those. nil (the default) is any character —
  the method is then tried everywhere, which is slow. Dispatches on the kind."
  identity)
(defmethod starts :default [_] nil)

(defmulti after
  "Where an inline of this kind may stand, by the character before it: nil (the
  default) — after anything; {:only \"chars\"} — only after one of these
  characters, or at the start of the text; {:not \"chars\"} — after any character
  but these (and at the start). Its `inline` method is not tried elsewhere, so a
  kind that begins with a letter (an address written bare) costs nothing inside
  a word. Dispatches on the kind."
  identity)
(defmethod after :default [_] nil)

(defmulti needs
  "The texts an inline of this kind cannot be without (an address has an \"@\"): a
  text, several (each of them needed), or nil (the default). Its `inline` method is
  not tried anywhere in a text that lacks one — asked once of a text, where a kind
  that begins with a letter is otherwise tried at every word. Say it from the
  grammar the kind is read with (`co.fwoar.peg/needs` of its rule), which cannot
  come apart from the rule as a text written here by hand would. Dispatches on the
  kind."
  identity)
(defmethod needs :default [_] nil)

(defmulti pair
  "Do two delimiter runs of this rule, an opener and a closer, make a node? ->
  {:use n :tag t}: the node's tag and how many delimiters of each run it takes
  (emphasis takes one or two; strikethrough all) — or nil when they do not pair.
  Dispatches on the rule: the kind whose `inline` made the runs."
  (fn [rule _opener _closer] rule))
(defmethod pair :default [_ _ _] nil)

(defmulti prepare
  "A pass over the whole document before its blocks are read: `state` is {:lines
  :ctx} -> the state, with lines taken out (blanked) and what they said put in
  the context — link reference definitions as (:refs ctx), footnotes. Run in the
  order of the dialect's :prepare. Dispatches on `kind`."
  (fn [kind _state] kind))

(defmulti complete
  "A pass over the finished tree -> the tree: what can only be done once every
  block is read (task items in lists, the footnotes' blocks). Run in the order
  of the dialect's :complete. Dispatches on `kind`."
  (fn [kind _tree _ctx] kind))

(defmulti draw
  "A node as HTML. `opts` are the drawing's own (:heading-id, :raw-filter, :link,
  :languages, and :tight? inside a tight list). Dispatches on the node's tag;
  by default a node is drawn as its children."
  (fn [_opts node] (first node)))

(defmulti text
  "A node's text without markup: an image's alt, a heading's id, a note's
  excerpt. Dispatches on the node's tag; by default its children's text."
  (fn [node] (first node)))

(defmulti drawing
  "Before a tree is drawn, what a :finish construct of the dialect needs set up
  -> the opts to draw with (footnotes number their references here). Dispatches
  on `kind`."
  (fn [kind _tree _opts] kind))

(defmulti append
  "HTML drawn after the tree's body by a :finish construct of the dialect (the
  footnotes' section). Dispatches on `kind`."
  (fn [kind _tree _opts] kind))

(defmulti code-block
  "A fenced code block as HTML, for a language the dialect turns on (:languages)
  — the first word of the block's info string; `info` is the whole of it. nil
  declines: the block is then drawn as any other, a <pre>. Dispatches on the
  language; by default it declines."
  (fn [_opts language _code _info] language))
(defmethod code-block :default [_ _ _ _] nil)

(def commonmark
  "The CommonMark dialect: the constructs of this namespace."
  {:blocks   [:indented-code :fence :atx :hr :quote :list :html-block :paragraph]
   :inlines  [:escape :code :autolink :html :entity :image :link :emphasis]
   :prepare  [:link-defs]
   :complete []
   :finish   []
   :languages []})

(defn extend-dialect
  "A dialect with more constructs. `more` maps a dialect key to the kinds to add:
  a vector is appended; {:before kind :add [kind ...]} puts them before one that
  is there (blocks before :paragraph, the fallback; an inline before the one it
  must be tried ahead of)."
  [dialect more]
  (reduce (fn [d [k spec]]
            (update d k (fn [v]
                          (let [v (vec v)]
                            (if (map? spec)
                              (let [i (count (take-while #(not= % (:before spec)) v))]
                                (vec (concat (subvec v 0 i) (:add spec) (subvec v i))))
                              (into v spec))))))
          dialect more))

;; ------------------------------------------------------------------ helpers

;; A text is read by its UTF-16 units, as numbers: a character taken out of a
;; string to be compared is, in JavaScript, a string made and a comparison of
;; strings — at every character of every page.

(defn- code
  "The UTF-16 unit at index i of a string."
  [s i]
  #?(:clj (int (.charAt ^String s (int i))) :cljs (.charCodeAt s i)))

(defn- len
  "How many UTF-16 units a string holds."
  [s]
  #?(:clj (.length ^String s) :cljs (.-length s)))

(defn- blank-code? "A space or a tab." [c] (or (== c 32) (== c 9)))
(defn- ws-code? "A space, a tab, a line end or a form feed." [c]
  (or (== c 32) (== c 9) (== c 10) (== c 13) (== c 12)))

(defn indent-of
  "The width of a line's leading whitespace (a tab counts to the next multiple of 4)."
  [line]
  (let [line (str line) n (len line)]
    (loop [i 0 w 0]
      (if (< i n)
        (let [c (code line i)]
          (cond (== c 32) (recur (inc i) (inc w))
                (== c 9)  (recur (inc i) (+ w (- 4 (mod w 4))))
                :else w))
        w))))

(defn strip-indent
  "The line with up to `n` columns of leading whitespace removed."
  [line n]
  (let [line (str line) size (len line)]
    (loop [i 0 w 0]
      (if (and (< i size) (< w n))
        (let [c (code line i)]
          (cond (== c 32) (recur (inc i) (inc w))
                (== c 9)  (let [w2 (+ w (- 4 (mod w 4)))]
                            (if (> w2 n)
                              (str (apply str (repeat (- w2 n) " ")) (subs line (inc i)))
                              (recur (inc i) w2)))
                :else (subs line i)))
        (subs line i)))))

(defn trim
  "A string without leading and trailing whitespace — spaces, tabs and line
  ends only: clojure.string/trim also takes a non-breaking space in JavaScript
  and not on the JVM."
  [s]
  (let [s (str s) n (len s)
        a (loop [i 0] (if (and (< i n) (ws-code? (code s i))) (recur (inc i)) i))
        b (loop [j n] (if (and (> j a) (ws-code? (code s (dec j)))) (recur (dec j)) j))]
    (if (and (zero? a) (== b n)) s (subs s a b))))

(defn triml
  "`trim`, at the start only."
  [s]
  (let [s (str s) n (len s)
        a (loop [i 0] (if (and (< i n) (ws-code? (code s i))) (recur (inc i)) i))]
    (if (zero? a) s (subs s a))))

(defn trimr-blanks
  "A string without the spaces and tabs at its end."
  [s]
  (let [s (str s) n (len s)
        b (loop [j n] (if (and (pos? j) (blank-code? (code s (dec j)))) (recur (dec j)) j))]
    (if (== b n) s (subs s 0 b))))

(defn blank?
  "Is the line nothing but spaces and tabs?"
  [line]
  (let [line (str line) n (len line)]
    (loop [i 0] (cond (>= i n) true (blank-code? (code line i)) (recur (inc i)) :else false))))

(defn first-word
  "A text up to its first whitespace."
  [s]
  (let [s (str s) n (len s)]
    (subs s 0 (loop [i 0] (if (and (< i n) (not (ws-code? (code s i)))) (recur (inc i)) i)))))

(defn split-lines
  "A text as its lines: a line ends at a line feed, a carriage return, or the two
  together; the text after the last line ending is a line too (an empty one, if
  there is none)."
  [text]
  (let [s (str text) n (len s)]
    (loop [i 0 from 0 out (transient [])]
      (if (>= i n)
        (persistent! (conj! out (subs s from)))
        (let [c (code s i)]
          (cond
            (== c 10) (recur (inc i) (inc i) (conj! out (subs s from i)))
            (== c 13) (let [j (if (and (< (inc i) n) (== (code s (inc i)) 10)) (+ i 2) (inc i))]
                        (recur j j (conj! out (subs s from i))))
            :else (recur (inc i) from out)))))))

;; ------------------------------------------------------------------ grammar
;;
;; What a line or a span of CommonMark looks like, as patterns (co.fwoar.peg). A rule
;; that reads a whole line ends in :end. A parsing expression grammar takes the
;; first alternative that matches and never goes back into it, so alternatives
;; are written so that the first to match is the one meant.

(def ^:private alpha [:in ["A" "Z"] ["a" "z"]])
(def ^:private digit [:in ["0" "9"]])
(def ^:private alnum [:in ["A" "Z"] ["a" "z"] ["0" "9"]])

(def ^:private html-block-tags
  ;; the tags that begin an HTML block wherever they stand; the longest first, so
  ;; that the first to match is the whole name ("header" before "head")
  (reverse
   (sort-by count
            ["address" "article" "aside" "base" "basefont" "blockquote" "body" "caption" "center" "col"
             "colgroup" "dd" "details" "dialog" "dir" "div" "dl" "dt" "fieldset" "figcaption" "figure"
             "footer" "form" "frame" "frameset" "h1" "h2" "h3" "h4" "h5" "h6" "head" "header" "hr" "html"
             "iframe" "legend" "li" "link" "main" "menu" "menuitem" "nav" "noframes" "ol" "optgroup"
             "option" "p" "param" "search" "section" "summary" "table" "tbody" "td" "tfoot" "th" "thead"
             "title" "tr" "track" "ul"])))

(defn- quoted
  "A title between two marks: its text kept as :title; a backslash takes the
  character after it with it."
  [open close]
  [:cat
   open
   [:as :title [:* [:alt
                    [:cat "\\" :any]
                    [:not-in (str close "\\")]]]]
   close])

(def ^:private grammar
  (peg/grammar
   {:sp      [:in " \t"]
    :ws      [:in " \t\n\r\f"]
    :ws-run  [:+ :ws]
    :indent3 [:repeat " " 0 3]
    ;; ASCII punctuation: what a backslash escapes
    :punct   [:in ["!" "/"] [":" "@"] ["[" "`"] ["{" "~"]]
    :escaped [:cat "\\" :punct]
    :ticks   [:+ "`"]

    ;; ---- lines
    :atx     [:cat :indent3 [:as :marks [:repeat "#" 1 6]]
              [:alt [:cat [:+ :sp] [:as :text [:* :any]]] ""] :end]
    :hr      [:cat :indent3
              [:alt [:repeat [:cat "*" [:* :sp]] 3 nil]
                    [:repeat [:cat "-" [:* :sp]] 3 nil]
                    [:repeat [:cat "_" [:* :sp]] 3 nil]]
              :end]
    ;; (the info string is kept with the blanks at its end: `fence-open` takes them off)
    :fence   [:cat [:as :ind :indent3] [:as :marks [:alt [:repeat "`" 3 nil] [:repeat "~" 3 nil]]]
              [:* :sp] [:as :info [:* :any]] :end]
    :bullet  [:cat [:as :ind :indent3] [:as :marker [:in "-*+"]] :after-marker]
    :ordered [:cat [:as :ind :indent3] [:as :num [:repeat digit 1 9]] [:as :delim [:in ".)"]] :after-marker]
    ;; a marker is followed by blanks and the item's text, or by the end of the line
    :after-marker [:alt [:cat [:as :gap [:+ :sp]] [:as :rest [:* :any]] :end]
                        [:cat [:as :gap ""] [:as :rest ""] :end]]
    :quote   [:cat :indent3 ">" [:? " "] [:as :inner [:* :any]] :end]
    :setext  [:cat :indent3 [:alt [:+ "="] [:+ "-"]] [:* :sp] :end]

    ;; ---- HTML
    :tag-name   [:cat alpha [:* [:alt alnum "-"]]]
    :attr-name  [:cat [:in "_:" ["A" "Z"] ["a" "z"]] [:* [:in "_.:-" ["A" "Z"] ["a" "z"] ["0" "9"]]]]
    :attr-value [:alt [:+ [:not-in " \t\n\r\f\"'=<>`"]]
                      [:cat "'" [:* [:not-in "'"]] "'"]
                      [:cat "\"" [:* [:not-in "\""]] "\""]]
    :attr       [:cat [:+ :ws] :attr-name [:? [:cat [:* :ws] "=" [:* :ws] :attr-value]]]
    :open-tag   [:cat "<" :tag-name [:* :attr] [:* :ws] [:? "/"] ">"]
    :close-tag  [:cat "</" :tag-name [:* :ws] ">"]
    :html-inline [:alt :open-tag :close-tag "<!-->" "<!--->"
                       [:cat "<!--" [:* [:cat [:! "-->"] :any]] "-->"]
                       [:cat "<?" [:* [:cat [:! "?>"] :any]] "?>"]
                       [:cat "<!" alpha [:* [:not-in ">"]] ">"]
                       [:cat "<![CDATA[" [:* [:cat [:! "]]>"] :any]] "]]>"]]
    ;; a line that is one tag and nothing else
    :html-line  [:cat :indent3 [:alt :open-tag :close-tag] [:* :sp] :end]
    ;; (these four are asked of the line in lower case)
    :html-block [:cat :indent3 "<" [:? "/"] (into [:alt] html-block-tags) [:alt [:in " \t>/"] :end]]
    :html-raw   [:cat :indent3 "<" [:alt "pre" "script" "style" "textarea"] [:alt [:in " \t>"] :end]]
    :html-comment [:cat :indent3 "<!--"]
    :html-pi    [:cat :indent3 "<?"]
    :html-decl  [:cat :indent3 "<!" [:in ["a" "z"]]]
    :html-cdata [:cat :indent3 "<![cdata["]

    ;; ---- links
    :autolink [:cat "<" [:as :url [:cat alpha [:repeat [:alt alnum [:in "+.-"]] 1 31] ":"
                                   [:* [:not-in " \t\n\r\f<>"]]]] ">"]
    :email    [:cat "<" [:as :addr [:cat [:+ [:alt alnum [:in ".!#$%&'*+/=?^_`{|}~-"]]] "@"
                                    :domain-label [:* [:cat "." :domain-label]]]] ">"]
    ;; letters and digits, hyphens only between them
    :domain-label [:cat alnum [:* [:cat [:* "-"] alnum]]]
    :entity   [:cat "&" [:alt [:cat alpha [:repeat alnum 1 31]]
                              [:cat "#" [:repeat digit 1 7]]
                              [:cat "#" [:in "xX"] [:repeat [:in ["0" "9"] ["A" "F"] ["a" "f"]] 1 6]]]
               ";"]
    :title    [:alt (quoted "\"" "\"") (quoted "'" "'")
                    [:cat "(" [:as :title [:* [:alt [:cat "\\" :any] [:not-in "()\\"]]]] ")"]]
    ;; a destination in angle brackets holds no line ending; a bare one holds no
    ;; whitespace, does not begin with <, and its parentheses balance (to any
    ;; depth) unless escaped
    :pointy   [:cat "<" [:as :dest [:* [:alt [:cat "\\" [:not-in "\n\r"]] [:not-in "<>\n\\"]]]] ">"]
    :bare-ch  [:alt :escaped [:cat "(" [:* :bare-ch] ")"] [:not-in " \t\n\r\f()"]]
    ;; ( destination "title" ) directly after a link's text
    :inline-dest [:cat "(" [:* [:in " \t\n"]]
                  [:alt :pointy [:cat [:! "<"] [:as :dest [:* :bare-ch]]]]
                  [:? [:cat [:+ [:in " \t\n"]] :title]]
                  [:* [:in " \t\n"]] ")"]
    ;; [label] after a link's text: a reference to a definition
    :ref-label [:cat "[" [:as :ref [:* [:not-in "]["]]] "]"]
    ;; [label]: destination "title", a line of its own
    :link-def [:cat :indent3 "[" [:as :label [:+ [:alt [:cat "\\" :any] [:not-in "][\\"]]]] "]:" [:* :sp]
               [:alt [:cat "<" [:as :dest [:* [:not-in "<>"]]] ">"]
                     [:cat [:! "<"] [:as :dest [:+ [:not-in " \t\n\r\f"]]]]]
               [:? [:cat [:+ :sp] :title]]
               [:* :sp] :end]}))

(defn- looks
  "Does the text read as the rule, from its start? -> the captures (a map, empty
  when the rule keeps nothing), or nil."
  [rule s]
  (:caps (peg/match grammar rule s)))

(defn esc
  "Text as HTML."
  [s]
  (-> (str s) (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;") (str/replace "\"" "&quot;")))

(defn unescape
  "Backslash escapes of punctuation taken off."
  [s]
  (peg/replace grammar :escaped (str s) (fn [{:keys [text]}] (subs text 1))))

(defn normal-label
  "A link label as it is matched: case folded, inner whitespace collapsed."
  [s]
  (str/lower-case (peg/replace grammar :ws-run (trim s) (constantly " "))))

(defn interrupts-paragraph?
  "Does line i end a paragraph it follows directly? A blank line does, and a
  line beginning a block that may interrupt one."
  [lines i ctx]
  (or (blank? (nth lines i))
      (boolean (some #(interrupts? % lines i ctx) (:blocks (:dialect ctx))))))

(declare parse-blocks parse-inline)

;; ------------------------------------------------------------- inline engine

(def ^:private punct "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~“”‘’—–…«»¿¡£€¥¢§©®°±×÷")
(defn punct? [c] (and c (str/includes? punct (str c))))
(defn space? [c] (or (nil? c) (contains? #{\space \tab \newline \return \u00a0} c)))

(defn delimiter-run
  "The run of `c` at position i of s, as a delimiter item: whether it can open
  or close is CommonMark's flanking rule (`_` is stricter inside words)."
  [s i rule]
  (let [n     (count s)
        c     (nth s i)
        prev  (when (pos? i) (nth s (dec i)))
        k     (loop [j i] (if (and (< j n) (= (nth s j) c)) (recur (inc j)) j))
        nx    (when (< k n) (nth s k))
        left  (and (not (space? nx)) (or (not (punct? nx)) (space? prev) (punct? prev)))
        right (and (not (space? prev)) (or (not (punct? prev)) (space? nx) (punct? nx)))
        open? (if (= c \_) (and left (or (not right) (punct? prev))) left)
        close? (if (= c \_) (and right (or (not left) (punct? nx))) right)]
    [k {:d c :n (- k i) :open? (boolean open?) :close? (boolean close?) :rule rule}]))

(defn- may-follow
  "A kind's `after` -> (fn [s i]): may it begin at index i, given the character
  before? nil where it may begin after anything."
  [where]
  (cond
    (:only where) (let [chars (:only where)]
                    (fn [s i] (or (zero? i) (str/includes? chars (subs s (dec i) i)))))
    (:not where)  (let [chars (:not where)]
                    (fn [s i] (or (zero? i) (not (str/includes? chars (subs s (dec i) i))))))
    :else nil))

(defn- needed-by
  "A kind's `needs`, as texts."
  [kind]
  (let [n (needs kind)] (cond (nil? n) [] (string? n) [n] :else (vec n))))

(defn- kinds-at
  "The inline kinds to try at a character (its code), in the dialect's order: an
  array [kind may? need kind may? need ...], `may?` as `may-follow` makes it,
  `need` an array of the texts the kind `needs` (or nil). Found once
  for each character in a parse: in a table for ASCII, a map for the rest."
  ^objects [ctx ^objects table c]
  (let [cache (:inline-cache ctx)]
    (or (if (and table (< c 128)) (aget table c) (get @cache c))
        (let [ch (str #?(:clj (char c) :cljs (.fromCharCode js/String c)))
              ks (object-array
                  (mapcat (fn [kind] [kind (may-follow (after kind)) (get (:inline-needed ctx) kind)])
                          (filter (fn [kind] (let [st (starts kind)] (or (nil? st) (str/includes? st ch))))
                                  (:inlines (:dialect ctx)))))]
          (if (and table (< c 128)) (aset table c ks) (vswap! cache assoc c ks))
          ks))))

(defn- scan
  "Inline text as a vector of items: strings, nodes and delimiter runs."
  [s ctx]
  (let [n (len s)
        ^objects table (:inline-table ctx)
        ;; the kinds' needs (each an array of texts) that this text does not meet:
        ;; asked of the text once, here, and of a kind by which array is its own
        ^objects all (:inline-need-arrays ctx)
        ^objects unmet (when all
                         (let [m (alength all) out (object-array m)]
                           (dotimes [k m]
                             (let [^objects need (aget all k)]
                               (when (loop [j 0]
                                       (cond (>= j (alength need)) false
                                             (not (str/includes? s (aget need j))) true
                                             :else (recur (inc j))))
                                 (aset out k need))))
                           out))
        lacks? (fn [need]
                 (loop [k 0]
                   (cond (>= k (alength unmet)) false
                         (identical? need (aget unmet k)) true
                         :else (recur (inc k)))))]
    ;; the text since the last item is s from `from` to i
    (loop [i 0 from 0 out []]
      (if (>= i n)
        (if (< from n) (conj out (subs s from)) out)
        (let [c (code s i)]
          (if (== c 10)
            ;; a line ending: a hard break after two spaces, else a soft one
            (let [text  (subs s from i)
                  hard? (str/ends-with? text "  ")
                  text  (trimr-blanks text)
                  out   (if (= text "") out (conj out text))
                  j     (loop [j (inc i)] (if (and (< j n) (blank-code? (code s j))) (recur (inc j)) j))]
              (recur j j (conj out (if hard? [:br {}] [:softbreak {}]))))
            (let [^objects ks (or (when (and table (< c 128)) (aget table c)) (kinds-at ctx table c))
                  m   (alength ks)
                  hit (loop [k 0]
                        (when (< k m)
                          (let [may? (aget ks (inc k)) need (aget ks (+ k 2))]
                            (or (when (and (or (nil? need) (not (lacks? need)))
                                           (or (nil? may?) (may? s i)))
                                  (inline (aget ks k) s i ctx))
                                (recur (+ k 3))))))]
              (if hit
                (let [j (nth hit 0)]
                  (recur j j (conj (if (< from i) (conj out (subs s from i)) out) (nth hit 1))))
                (recur (inc i) from out)))))))))

(defn- run-text [x] (apply str (repeat (:n x) (str (:d x)))))

(defn- pair-delimiters
  "CommonMark's delimiter algorithm over scanned items: each closing run is
  matched with the nearest opening run before it that `pair` accepts."
  [items]
  (loop [items (vec items) i 0]
    (if (>= i (count items))
      (mapv (fn [x] (if (map? x) (run-text x) x)) items)
      (let [closer (nth items i)]
        (if-not (and (map? closer) (:close? closer))
          (recur items (inc i))
          (let [[j made] (loop [j (dec i)]
                           (when (>= j 0)
                             (let [o (nth items j)]
                               (if-let [m (and (map? o) (:open? o) (= (:d o) (:d closer)) (= (:rule o) (:rule closer))
                                               (pair (:rule closer) o closer))]
                                 [j m]
                                 (recur (dec j))))))]
            (if (nil? j)
              ;; nothing opens it: it stays, as an opener if it can be one, else as text
              (recur (if (:open? closer) items (assoc items i (run-text closer))) (inc i))
              (let [opener  (nth items j)
                    use     (:use made)
                    inner   (mapv (fn [x] (if (map? x) (run-text x) x)) (subvec items (inc j) i))
                    node    (into [(:tag made) {}] inner)
                    opener' (update opener :n - use)
                    closer' (update closer :n - use)
                    before  (cond-> (subvec items 0 j) (pos? (:n opener')) (conj opener'))
                    after   (cond->> (subvec items (inc i)) (pos? (:n closer')) (cons closer'))]
                ;; go on from the node: what is left of the closer follows it
                (recur (vec (concat before [node] after)) (count before))))))))))

(defn- merge-text [items]
  (reduce (fn [out x]
            (if (and (string? x) (string? (peek out)))
              (conj (pop out) (str (peek out) x))
              (conj out x)))
          [] items))

(defn parse-inline
  "Inline text -> its nodes."
  [s ctx]
  (->> (scan (trim s) ctx) pair-delimiters merge-text (remove #(= "" %)) vec))

;; --------------------------------------------------------- CommonMark inlines

(defmethod starts :escape [_] "\\")
(defmethod inline :escape [_ s i _]
  (let [nx (when (< (inc i) (count s)) (nth s (inc i)))]
    (cond (= nx \newline) [(+ i 2) [:br {}]]
          (and nx (peg/match grammar :punct s (inc i))) [(+ i 2) (str nx)]
          :else nil)))

(defmethod starts :code [_] "`")
(defn- ticks-at
  "How many backticks stand at index i."
  [s i]
  (if-let [m (peg/match grammar :ticks s i)] (- (:end m) i) 0))

(defmethod inline :code [_ s i _]
  (let [n     (count s)
        k     (ticks-at s i)
        ticks (subs s i (+ i k))
        close (loop [j (+ i k)]
                (when-let [j (str/index-of s ticks j)]
                  (if (and (or (>= (+ j k) n) (not= (nth s (+ j k)) \`))
                           (not= (nth s (dec j)) \`))
                    j
                    (recur (+ j (ticks-at s j))))))]
    (if close
      (let [body (str/replace (subs s (+ i k) close) "\n" " ")
            body (if (and (> (count body) 1) (str/starts-with? body " ") (str/ends-with? body " ")
                          (some #(not= % \space) body))
                   (subs body 1 (dec (count body)))
                   body)]
        [(+ close k) [:code {} body]])
      ;; no closing run: the backticks are text
      [(+ i k) ticks])))

(def ^:private url-safe
  "The characters a URL holds as they are."
  (set "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~:/?#@!$&'()*+,;=%"))

(defn encode-url
  "A link destination as an href: characters outside what a URL holds are
  percent-encoded (as UTF-8), existing escapes left alone."
  [url]
  (let [s (str url) n (count s)]
    (loop [i 0 out []]
      (if (>= i n)
        (apply str out)
        (if (contains? url-safe (nth s i))
          (recur (inc i) (conj out (subs s i (inc i))))
          ;; one character: two units, where it lies beyond the basic plane
          (let [c (code s i)
                j (if (and (<= 0xD800 c 0xDBFF) (< (inc i) n) (<= 0xDC00 (code s (inc i)) 0xDFFF)) (+ i 2) (inc i))
                ch (subs s i j)]
            (recur j (conj out #?(:clj (apply str (map #(format "%%%02X" (bit-and % 0xff)) (.getBytes ^String ch "UTF-8")))
                                  ;; (half a pair alone is no character: the replacement character)
                                  :cljs (try (js/encodeURIComponent ch) (catch :default _ "%EF%BF%BD")))))))))))

(defmethod starts :autolink [_] "<")
(defmethod inline :autolink [_ s i _]
  (if-let [{:keys [end caps]} (peg/match grammar :autolink s i)]
    [end [:a {:href (encode-url (:url caps))} (:url caps)]]
    (when-let [{:keys [end caps]} (peg/match grammar :email s i)]
      (let [addr (:addr caps)]
        ;; no part of the domain is longer than 63 characters
        (when (loop [j (inc (str/index-of addr "@")) run 0]
                (cond (> run 63) false
                      (>= j (count addr)) true
                      (= (nth addr j) \.) (recur (inc j) 0)
                      :else (recur (inc j) (inc run))))
          [end [:a {:href (str "mailto:" addr)} addr]])))))

(defmethod starts :html [_] "<")
(defmethod inline :html [_ s i _]
  (when-let [{:keys [end]} (peg/match grammar :html-inline s i)]
    [end [:raw {} (subs s i end)]]))

(defmethod starts :entity [_] "&")
(defmethod inline :entity [_ s i _]
  ;; kept as written: the browser reads it
  (when-let [{:keys [end]} (peg/match grammar :entity s i)]
    [end [:raw {} (subs s i end)]]))

(defn find-closing
  "The index of the `]` closing the bracket opened just before `from`, skipping
  nested brackets, code spans and escapes; nil if there is none."
  [s from]
  (let [size (len s)]
    (loop [i from depth 0]
      (when (< i size)
        (let [c (code s i)]
          (cond
            (== c 92) (recur (+ i 2) depth)                 ; a backslash
            (== c 96) (let [n (ticks-at s i)                ; a backtick
                            j (str/index-of s (subs s i (+ i n)) (+ i n))]
                        (recur (if j (+ j n) (+ i n)) depth))
            (== c 91) (recur (inc i) (inc depth))           ; [
            (== c 93) (if (zero? depth) i (recur (inc i) (dec depth))) ; ]
            :else (recur (inc i) depth)))))))

(defn- bracketed
  "An image or link whose `[` is at `open`: [next-i node], or nil."
  [s open image? ctx]
  (when-let [close (find-closing s (inc open))]
    (let [label (subs s (inc open) close)
          after (inc close) ; where what follows the label begins
          made  (fn [href title len]
                  (let [attrs (cond-> {} title (assoc :title (unescape title)))
                        href  (encode-url (unescape href))]
                    [(+ (inc close) len)
                     (if image?
                       (let [alt (apply str (map #(if (string? %) % (text %)) (parse-inline label (assoc ctx :in-link? false))))]
                         [:img (assoc attrs :src href :alt alt)])
                       (into [:a (assoc attrs :href href)]
                             (parse-inline label (assoc ctx :in-link? true))))]))]
      (when (or image? (not (:in-link? ctx)))
        (if-let [{:keys [end caps]} (peg/match grammar :inline-dest s after)]
          (made (:dest caps "") (:title caps) (- end after))
          (let [m   (peg/match grammar :ref-label s after)
                ref (:ref (:caps m))
                key (normal-label (if (seq ref) ref label))]
            (when-let [{:keys [href title]} (get (:refs ctx) key)]
              (made href title (if m (- (:end m) after) 0)))))))))

(defmethod starts :image [_] "!")
(defmethod inline :image [_ s i ctx]
  (when (and (< (inc i) (count s)) (= (nth s (inc i)) \[))
    (bracketed s (inc i) true ctx)))

(defmethod starts :link [_] "[")
(defmethod inline :link [_ s i ctx] (bracketed s i false ctx))

(defmethod starts :emphasis [_] "*_")
(defmethod inline :emphasis [_ s i _] (delimiter-run s i :emphasis))
(defmethod pair :emphasis [_ o c]
  ;; the rule of three: runs that could both open and close do not pair when
  ;; their lengths sum to a multiple of three, unless both are
  (when-not (and (or (:close? o) (:open? c))
                 (zero? (mod (+ (:n o) (:n c)) 3))
                 (not (and (zero? (mod (:n o) 3)) (zero? (mod (:n c) 3)))))
    (if (and (>= (:n o) 2) (>= (:n c) 2)) {:use 2 :tag :strong} {:use 1 :tag :em})))

;; ---------------------------------------------------------- CommonMark blocks

(defn fence-open
  "A fenced code block's opening line -> {:indent :char :n :info}, or nil."
  [line]
  (when-let [{:keys [ind marks info]} (looks :fence line)]
    (let [info (trimr-blanks info)]
      ;; a backtick fence's info string holds no backtick
      (when-not (and (= (first marks) \`) (str/includes? info "`"))
        {:indent (count ind) :char (first marks) :n (count marks) :info info}))))

(defn fence-close? [line {:keys [char n]}]
  (when-let [{:keys [marks info]} (looks :fence line)]
    (and (= (first marks) char) (>= (count marks) n) (= (trimr-blanks info) ""))))

(defn list-start
  "A list item's first line -> {:ordered? :marker :start :width (content column)
  :rest (the text after the marker) :empty?}, or nil."
  [line]
  (let [made (fn [ind marker spaces rest ordered? start]
               (let [mw   (+ (count ind) (count marker))
                     sw   (indent-of (str (apply str (repeat mw " ")) spaces rest))
                     gap  (- sw mw)
                     none (= rest "")]
                 {:ordered? ordered? :marker (str (last marker)) :start start :empty? none
                  ;; five or more spaces after the marker begin an indented code block inside the item
                  :width (if (or none (> gap 4)) (inc mw) (+ mw gap))
                  :rest  (if (> gap 4) (str (apply str (repeat (- gap 1) " ")) rest) rest)}))]
    (when-not (looks :hr line)
      (if-let [{:keys [ind marker gap rest]} (looks :bullet line)]
        (made ind marker gap rest false nil)
        (when-let [{:keys [ind num delim gap rest]} (looks :ordered line)]
          (made ind (str num delim) gap rest true #?(:clj (Long/parseLong num) :cljs (js/parseInt num 10))))))))

(defmethod block :indented-code [_ lines i _]
  (when (>= (indent-of (nth lines i)) 4)
    (let [n   (count lines)
          end (loop [j (inc i) last-content i]
                (cond (>= j n) (inc last-content)
                      (blank? (nth lines j)) (recur (inc j) last-content)
                      (>= (indent-of (nth lines j)) 4) (recur (inc j) j)
                      :else (inc last-content)))]
      [end [:pre {} (str (str/join "\n" (map #(strip-indent % 4) (subvec lines i end))) "\n")]])))

(defmethod block :fence [_ lines i _]
  (when-let [open (fence-open (nth lines i))]
    (let [[j body] (loop [j (inc i) body []]
                     (cond
                       (>= j (count lines)) [(count lines) body]
                       (fence-close? (nth lines j) open) [(inc j) body]
                       :else (recur (inc j) (conj body (strip-indent (nth lines j) (:indent open))))))]
      [j [:pre {:info (unescape (:info open))} (if (seq body) (str (str/join "\n" body) "\n") "")]])))
(defmethod interrupts? :fence [_ lines i _] (boolean (fence-open (nth lines i))))

(defn- without-closing-marks
  "A heading's text without a closing run of #s: one that follows a blank (or is
  the whole text); `text` begins with a blank."
  [text]
  (let [bare    (trimr-blanks text)
        unmarked (subs bare 0 (loop [j (count bare)] (if (and (pos? j) (= (nth bare (dec j)) \#)) (recur (dec j)) j)))]
    (if (and (not= unmarked bare) (not= unmarked (trimr-blanks unmarked)))
      (trimr-blanks unmarked)
      text)))

(defmethod block :atx [_ lines i ctx]
  (when-let [{:keys [marks text]} (looks :atx (nth lines i))]
    ;; a closing run of #s, after a space or alone, is not part of the heading
    (let [text (without-closing-marks (str " " (or text "")))]
      [(inc i) (into [:h {:level (count marks) :raw text}] (parse-inline text ctx))])))
(defmethod interrupts? :atx [_ lines i _] (boolean (looks :atx (nth lines i))))

(defmethod block :hr [_ lines i _]
  (when (looks :hr (nth lines i)) [(inc i) [:hr {}]]))
(defmethod interrupts? :hr [_ lines i _] (boolean (looks :hr (nth lines i))))

(defmethod block :quote [_ lines i ctx]
  (when (looks :quote (nth lines i))
    (let [n (count lines)
          [j body] (loop [j i body []]
                     (if (>= j n)
                       [j body]
                       (let [l (nth lines j)]
                         (if-let [{:keys [inner]} (looks :quote l)]
                           (recur (inc j) (conj body inner))
                           ;; a paragraph inside the quote may go on without the marker
                           (if (and (seq body) (not (blank? (peek body))) (not (interrupts-paragraph? lines j ctx))
                                    (not (list-start l)) (not (fence-open (peek body)))
                                    (not (looks :atx (peek body)))
                                    (< (indent-of (peek body)) 4))
                             ;; such a line is paragraph text whatever it looks like:
                             ;; one that reads as a setext underline is kept from being one
                             (recur (inc j) (conj body (if (looks :setext l) (str "\\" (triml l)) l)))
                             [j body])))))]
      [j (into [:blockquote {}] (:blocks (parse-blocks body ctx)))])))
(defmethod interrupts? :quote [_ lines i _] (boolean (looks :quote (nth lines i))))

(defn- list-start-of
  "`list-start` of a line of the document being parsed: a line is asked about
  several times running (does it interrupt the item before it, is it an item
  of the same list, what item is it), so the last answer is kept."
  [ctx line]
  (if-let [kept (:list-start ctx)]
    (let [[asked answer] @kept]
      (if (identical? asked line)
        answer
        (let [answer (list-start line)]
          (vreset! kept [line answer])
          answer)))
    (list-start line)))

(defmethod block :list [_ lines i ctx]
  (when-let [first-item (list-start-of ctx (nth lines i))]
    (let [same? (fn [l] (and l (= (:ordered? l) (:ordered? first-item)) (= (:marker l) (:marker first-item))))]
      (loop [j i items [] loose? false]
        (let [start (when (< j (count lines)) (list-start-of ctx (nth lines j)))]
          (if-not (same? start)
            [j (into [(if (:ordered? first-item) :ol :ul)
                      (cond-> {:tight (not loose?)}
                        (:ordered? first-item) (assoc :start (:start first-item)))]
                     (for [blocks items] (into [:li {}] blocks)))]
            (let [width (:width start)
                  ;; the item's lines: the first, then those indented to its content
                  ;; column, blank ones, and lines continuing a paragraph lazily
                  [k body] (loop [k (inc j) body [(:rest start)] in-fence nil]
                             (if (>= k (count lines))
                               [k body]
                               (let [line (nth lines k)]
                                 (cond
                                   (blank? line)
                                   ;; a blank line stays in the item if indented content follows
                                   (let [m (loop [m k] (if (and (< m (count lines)) (blank? (nth lines m))) (recur (inc m)) m))]
                                     (if (and (< m (count lines)) (>= (indent-of (nth lines m)) width)
                                              ;; an item that began empty takes no content after a blank line
                                              (not (and (:empty? start) (= body [""]))))
                                       (recur m (into body (repeat (- m k) "")) in-fence)
                                       [k body]))
                                   (>= (indent-of line) width)
                                   (let [l (strip-indent line width)]
                                     (recur (inc k) (conj body l)
                                            (cond (and in-fence (fence-close? l in-fence)) nil
                                                  in-fence in-fence
                                                  :else (fence-open l))))
                                   ;; lazy continuation of the item's last paragraph
                                   (and (not in-fence) (not (blank? (peek body)))
                                        (not (interrupts-paragraph? lines k ctx)) (not (list-start-of ctx line))
                                        (not (looks :setext line))
                                        (not (fence-open (peek body))))
                                   (recur (inc k) (conj body line) in-fence)
                                   :else [k body]))))
                  {:keys [blocks gap?]} (parse-blocks body ctx)
                  ;; blank lines between this item and the next make the list loose
                  m (loop [m k] (if (and (< m (count lines)) (blank? (nth lines m))) (recur (inc m)) m))
                  more? (and (< m (count lines)) (same? (list-start-of ctx (nth lines m))))]
              (recur (if more? m k)
                     (conj items blocks)
                     (or loose? gap? (and more? (> m k)))))))))))
(defmethod interrupts? :list [_ lines i ctx]
  (when-let [l (list-start-of ctx (nth lines i))]
    ;; an empty item, or an ordered one not starting at 1, does not interrupt
    (and (not (:empty? l)) (or (not (:ordered? l)) (= 1 (:start l))))))

(def ^:private html-ends
  ;; the HTML blocks that run to a closing mark, not to a blank line: the rule
  ;; that begins one (asked of the line in lower case), and what a line (in
  ;; lower case) holds that ends it
  [[:html-raw     ["</pre>" "</script>" "</style>" "</textarea>"]]
   [:html-comment ["-->"]]
   [:html-pi      ["?>"]]
   [:html-decl    [">"]]
   [:html-cdata   ["]]>"]]])

(defmethod block :html-block [_ lines i _]
  (let [line (nth lines i)
        low  (str/lower-case line)
        n    (count lines)]
    (if-let [ends (some (fn [[start ends]] (when (looks start low) ends)) html-ends)]
      (let [ends? (fn [l] (let [l (str/lower-case l)] (some #(str/includes? l %) ends)))
            stop  (loop [j i] (cond (>= j n) j (ends? (nth lines j)) (inc j) :else (recur (inc j))))]
        [stop [:html {} (str/join "\n" (subvec lines i stop))]])
      (when (or (looks :html-block low) (looks :html-line line))
        (let [stop (loop [j i] (if (or (>= j n) (blank? (nth lines j))) j (recur (inc j))))]
          [stop [:html {} (str/join "\n" (subvec lines i stop))]])))))
(defmethod interrupts? :html-block [_ lines i _]
  ;; every kind but the last (a line that is only a tag) may interrupt a paragraph
  ;; (asked at every line of a paragraph: one with no "<" in it is not looked at)
  (let [line (nth lines i)]
    (and (str/includes? line "<")
         (let [low (str/lower-case line)]
           (boolean (or (looks :html-block low) (some (fn [[start _]] (looks start low)) html-ends)))))))

(defmethod block :paragraph [_ lines i ctx]
  ;; a paragraph, or a setext heading: the fallback
  (let [n (count lines)
        [end setext]
        (loop [j (inc i)]
          (cond
            (>= j n) [j nil]
            (looks :setext (nth lines j))
            [(inc j) (if (str/includes? (nth lines j) "=") 1 2)]
            (interrupts-paragraph? lines j ctx) [j nil]
            :else (recur (inc j))))
        body (subvec lines i (if setext (dec end) end))
        text (str/join "\n" (map triml body))]
    [end (if setext
           (into [:h {:level setext :raw text}] (parse-inline text ctx))
           (into [:p {}] (parse-inline text ctx)))]))

(defn parse-blocks
  "Lines -> {:blocks [node ...] :gap? (a blank line separated two of them)}."
  [lines ctx]
  (let [lines (vec lines)
        n     (count lines)
        kinds (:blocks (:dialect ctx))]
    (loop [i 0 out [] gap? false blank-before? false]
      (if (>= i n)
        {:blocks out :gap? gap?}
        (let [line (nth lines i)]
          (if (blank? line)
            (recur (inc i) out gap? true)
            (let [[j node] (some #(block % lines i ctx) kinds)]
              (recur j (if node (conj out node) out)
                     (or gap? (and blank-before? (boolean (seq out))))
                     false))))))))

;; ------------------------------------------------- link reference definitions

(defn outside-fences
  "Walk the lines, telling `f` of each one outside fenced code: (f acc line i
  lines para?) -> [acc keep? skip], where keep? says whether the line stays and
  skip how many lines after it were used up with it. -> [acc lines]."
  [lines acc f]
  (let [lines (vec lines)]
    (loop [i 0 out [] acc acc fence nil para? false]
      (if (>= i (count lines))
        [acc out]
        (let [line (nth lines i)]
          (cond
            fence (recur (inc i) (conj out line) acc (when-not (fence-close? line fence) fence) false)
            (fence-open line) (recur (inc i) (conj out line) acc (fence-open line) false)
            :else
            (let [[acc' keep? skip] (f acc line i lines para?)
                  skip (or skip 0)]
              (recur (+ i 1 skip)
                     (into (conj out (if keep? line "")) (repeat skip ""))
                     acc' nil
                     (and keep? (not (blank? line)) (< (indent-of line) 4))))))))))

(defmethod prepare :link-defs [_ state]
  (let [[refs lines]
        (outside-fences
         (:lines state) (:refs (:ctx state) {})
         (fn [refs line _ _ para?]
           (if-let [{:keys [label dest title]} (when-not para? (looks :link-def line))]
             (let [key (normal-label (unescape label))]
               ;; the first definition of a label stands
               [(if (or (contains? refs key) (= key "")) refs
                    (assoc refs key {:href dest :title title}))
                false 0])
             [refs true 0])))]
    (-> state (assoc :lines lines) (assoc-in [:ctx :refs] refs))))

;; ------------------------------------------------------------------- parsing

(defn- missing
  "The constructs a dialect turns on that have no method to read them."
  [dialect]
  (-> []
      (into (remove #(get-method block %)) (:blocks dialect))
      (into (remove #(get-method inline %)) (:inlines dialect))
      (into (remove #(get-method prepare %)) (:prepare dialect))
      (into (remove #(get-method complete %)) (:complete dialect))))

(defn- ensure-constructs!
  "A dialect is data; its constructs' methods live in the namespaces that define
  them (:namespaces). When this namespace is loaded again on its own — a REPL
  reloading one file — its multimethods are new and those methods are gone,
  though the dialect is still there. On the JVM the dialect's namespaces are
  then loaded again; if constructs are still missing, say which."
  [dialect]
  (when (seq (missing dialect))
    #?(:clj (doseq [ns-name (:namespaces dialect)] (require ns-name :reload)))
    (when-let [still (seq (missing dialect))]
      (throw (ex-info (str "Markdown constructs with no method: " (str/join " " still)
                           " — the namespace that defines them is not loaded"
                           (when-let [nss (seq (:namespaces dialect))] (str " (" (str/join ", " nss) ")")))
                      {:missing (vec still)})))))

(defn parse
  "Markdown text -> its tree, in a dialect (CommonMark's when none is given)."
  ([text] (parse text commonmark))
  ([text dialect]
   (ensure-constructs! dialect)
   (let [lines (split-lines text)
         ;; the text's final line ending does not begin another line
         lines (if (and (> (count lines) 1) (= "" (peek lines))) (pop lines) lines)
         ;; what each inline kind needs of a text (an array of texts), asked of the
         ;; kinds once for a parse
         needed (into {} (for [kind (:inlines dialect)
                               :let [n (needed-by kind)]
                               :when (seq n)]
                           [kind (object-array n)]))
         state (reduce (fn [state kind] (prepare kind state))
                       {:lines lines :ctx {:dialect dialect :refs {} :inline-cache (volatile! {})
                                           :inline-needed needed
                                           :inline-need-arrays (when (seq needed) (object-array (vals needed)))
                                           :inline-table (object-array 128)
                                           :list-start (volatile! [nil nil])}}
                       (:prepare dialect))
         ctx   (:ctx state)
         body  (:blocks (parse-blocks (:lines state) ctx))]
     (reduce (fn [tree kind] (complete kind tree ctx))
             (into [:doc {:finish (vec (:finish dialect)) :languages (vec (:languages dialect))}] body)
             (:complete dialect)))))

;; ------------------------------------------------------------------- drawing

(defn- with-attributes
  "HTML that begins with an element, with more attributes on that element (after
  its name): `attrs` is [[name value] ...]. HTML that does not begin with one —
  text, a node drawn as its children — is left as it is."
  [html attrs]
  (let [n (count html)]
    (if (and (seq attrs) (> n 1) (= \< (nth html 0)) (not (#{\/ \! \?} (nth html 1))))
      (let [end (loop [i 1] (if (and (< i n) (not (#{\space \> \/ \newline \tab} (nth html i)))) (recur (inc i)) i))]
        (str (subs html 0 end)
             (apply str (for [[k v] attrs :when (some? v)] (str " " k "=\"" (esc (str v)) "\"")))
             (subs html end)))
      html)))

(defn children-html
  "Nodes as HTML, one after another. A node the drawing's `:attributes` (fn
  [opts node] -> [[name value] ...] or nil) gives attributes has them on the
  element it is drawn as (its outermost): how an application makes a node more
  than markup — a presentation of what it stands for."
  [opts nodes]
  (let [more (:attributes opts)]
    (apply str (map (fn [n]
                      (cond
                        (string? n) (esc n)
                        more        (with-attributes (draw opts n) (more opts n))
                        :else       (draw opts n)))
                    nodes))))

(defn text-of
  "A node's text, without markup."
  [node]
  (if (string? node) node (text node)))

(defmethod text :default [node] (apply str (map text-of (drop 2 node))))
(defmethod text :softbreak [_] " ")
(defmethod text :br [_] " ")
(defmethod text :raw [_] "")
(defmethod text :img [node] (:alt (second node)))

(defn attrs-html
  "The named attributes of a node that have a value, as HTML."
  [m ks]
  (apply str (for [k ks :let [v (get m k)] :when (some? v)] (str " " (name k) "=\"" (esc v) "\""))))

(defn inner-html
  "A node's children as HTML."
  [opts node]
  (children-html (dissoc opts :tight?) (drop 2 node)))

(defmethod draw :default [opts node] (inner-html opts node))
(defmethod draw :p [opts node]
  (if (:tight? opts) (inner-html opts node) (str "<p>" (inner-html opts node) "</p>\n")))
(defmethod draw :h [opts [_ {:keys [level]} :as node]]
  (str "<h" level (when-let [id-of (:heading-id opts)] (str " id=\"" (esc (id-of node)) "\"")) ">"
       (inner-html opts node) "</h" level ">\n"))
(defmethod draw :hr [_ _] "<hr>\n")

(defn plain-code-block
  "A code block as it is by default: <pre><code>, its language as a class."
  [language code]

  (str "<pre><code"
       (when (seq language)
         (str " class=\"language-" (esc language) "\""))
       ">"
       (esc code)
       "</code></pre>\n"))

(defmethod draw :pre [opts [_ {:keys [info]} code]]
  ;; a language the dialect turned on is drawn by its `code-block` method; all
  ;; else, and whatever a method declines, is a <pre>
  (let [language (first-word (trim (str info)))]
    (or (when (contains? (:languages opts)
                         language)
          (code-block opts
                      language
                      code
                      (trim (str info))))
        (plain-code-block language
                          code))))

(defmethod draw :blockquote [opts node]
  (str "<blockquote>\n"
       (inner-html opts node)
       "</blockquote>\n"))

(defn- list-html [opts [tag attrs & items]]
  (str "<" (name tag) (when (and (= tag :ol) (not= 1 (:start attrs))) (str " start=\"" (:start attrs) "\"")) ">\n"
       (apply str
              (for [[_ item-attrs & blocks] items]
                (str "<li" (attrs-html item-attrs [:class]) ">"
                     (if (:tight attrs)
                       (apply str (map-indexed
                                   (fn [i b]
                                     (let [h (children-html (assoc opts :tight? true) [b])]
                                       ;; a block after bare text begins on its own line
                                       (if (and (pos? i) (not= :p (first b))) (str "\n" h) h)))
                                   blocks))
                       (str (when (seq blocks) "\n") (children-html (dissoc opts :tight?) blocks)))
                     "</li>\n")))
       "</" (name tag) ">\n"))
(defmethod draw :ul [opts node] (list-html opts node))
(defmethod draw :ol [opts node] (list-html opts node))

(defmethod draw :html [opts [_ _ raw]] (str ((or (:raw-filter opts) identity) raw) "\n"))
(defmethod draw :raw [opts [_ _ raw]] ((or (:raw-filter opts) identity) raw))
(defmethod draw :em [opts node] (str "<em>" (inner-html opts node) "</em>"))
(defmethod draw :strong [opts node] (str "<strong>" (inner-html opts node) "</strong>"))
(defmethod draw :code [_ [_ _ code]] (str "<code>" (esc code) "</code>"))
;; a dialect may say how a link is drawn: :link (fn [attrs inner-html]) -> HTML
(defmethod draw :a [opts [_ attrs :as node]]
  (if-let [link (:link opts)]
    (link attrs (inner-html opts node))
    (str "<a" (attrs-html attrs [:href :title]) ">" (inner-html opts node) "</a>")))
(defmethod draw :img [_ [_ attrs]] (str "<img" (attrs-html attrs [:src :alt :title]) ">"))
(defmethod draw :br [_ _] "<br>\n")
(defmethod draw :softbreak [_ _] "\n")

(defn html
  "A tree as HTML: its blocks, then whatever its dialect's :finish constructs
  append. opts are the drawing's own (see each construct): :heading-id (fn
  [node] -> id), :raw-filter (fn [html] -> html), :attributes (fn [opts node] ->
  [[name value] ...]: more attributes on the element a node is drawn as)."
  ([tree] (html tree nil))
  ([tree opts]
   (let [[_ {:keys [finish languages]} & blocks] tree
         opts (assoc opts :languages (set languages))
         opts (reduce (fn [opts kind] (drawing kind tree opts)) opts finish)]
     (pp/cl-format nil
                   "~a~{~@[~a~]~}"
                   (children-html opts blocks)
                   (map (fn [kind]
                          (append kind tree opts))
                        finish)))))
