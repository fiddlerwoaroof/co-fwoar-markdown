# co.fwoar/markdown

A Markdown engine for Clojure and ClojureScript.

- **One piece of portable code** (`.cljc`): a server and a browser parse and
  draw the same text to the same HTML.
- **CommonMark**, checked against the specification's own examples.
- **A dialect is built out of constructs.** GitHub's tables, strikethrough,
  bare links and task lists are here as an example
  (`co.fwoar.markdown.gfm`); your own syntax is added the same way, without
  touching the engine.
- **No regular expressions.** What a line or a span looks like is a rule of a
  [co.fwoar/peg](https://github.com/fiddlerwoaroof/co-fwoar-peg) grammar.

## Add it

```clojure
;; deps.edn
{:deps {co.fwoar/markdown {:git/url "https://github.com/fiddlerwoaroof/co-fwoar-markdown"
                           :git/sha "<the commit you want>"}}}
```

## Text to HTML

```clojure
(require '[co.fwoar.markdown :as md])

(md/html (md/parse "# Hi *there*\n\nA [link](https://example.com)." md/commonmark) {})
;=> "<h1>Hi <em>there</em></h1>\n<p>A <a href=\"https://example.com\">link</a>.</p>\n"
```

`parse` gives a tree, `html` draws it. They are two steps so that you can look
at, or change, what was read before it is drawn.

```clojure
(md/parse "# Hi *there*" md/commonmark)
;=> [:doc {...} [:h {:level 1 ...} "Hi " [:em {} "there"]]]
```

A node is `[tag attrs child ...]`; a child is a node or a string.

## GitHub's Markdown

```clojure
(require '[co.fwoar.markdown.gfm :as gfm])

(md/html (md/parse "| a | b |\n|---|---|\n| 1 | ~~2~~ |" gfm/dialect) gfm/html-opts)
;=> a <table>, with <del>2</del> in its last cell
```

## Adding a construct of your own

A dialect is data: which constructs are on, in the order they are tried.

```clojure
{:blocks [...] :inlines [...] :prepare [...] :complete [...] :finish [...]
 :languages [...] :namespaces [...]}
```

A construct is a keyword with methods on the engine's multimethods. The ones
you will use most:

| Multimethod | What it says |
|---|---|
| `block` | a block of this kind begins at this line: where it ends, and its node |
| `interrupts?` | may such a block end a paragraph it directly follows? |
| `inline` | an inline of this kind begins at this position: where it ends, and its node |
| `starts` | the characters such an inline can begin with |
| `after` | the characters such an inline may directly follow (`{:only "…"}`), or may not (`{:not "…"}`) |
| `needs` | the texts such an inline cannot be without: it is not tried in a text that lacks one. Say it from the kind's grammar rule (`(peg/needs grammar :bare-email)` → `["." "@"]`), not by hand |
| `draw` | a node's HTML, by its tag |
| `text` | a node's text without markup |
| `code-block` | HTML for a fenced block in a language the dialect turns on |

`starts` and `after` are what keep a construct cheap: an `inline` method is
tried only at a character it can begin with, standing after one it may follow.
Give a construct that begins with a letter an `after` — an address written
bare may not begin inside a word — or its method runs at every letter of every
page.

The whole protocol, with every method's arguments, is in the docstring of
`co.fwoar.markdown`. `co.fwoar.markdown.gfm` is the worked example: read how
strikethrough is one `inline` method and one `pair` method, and how a table is
one `block` method.

For example, `==highlighted==` text — four methods and one line of dialect:

```clojure
(ns my.highlight
  (:require [co.fwoar.markdown :as md]))

;; "=" opens and closes as "*" does for emphasis: a delimiter run
(defmethod md/starts :highlight [_] "=")
(defmethod md/inline :highlight [_ s i _] (md/delimiter-run s i :highlight))

;; two on each side make a node
(defmethod md/pair :highlight [_ opener closer]
  (when (and (= 2 (:n opener)) (= 2 (:n closer))) {:use 2 :tag :mark}))

(defmethod md/draw :mark [opts node]
  (str "<mark>" (md/inner-html opts node) "</mark>"))

(def dialect (md/extend-dialect md/commonmark {:inlines [:highlight]}))

(md/html (md/parse "This is ==important==." dialect) {})
;=> "<p>This is <mark>important</mark>.</p>\n"
```

## What it promises

`test/co/fwoar/markdown_spec_test.cljc` runs the CommonMark specification's
examples, and GitHub's for `co.fwoar.markdown.gfm`.
`test/spec/expected-failures.edn` lists the ones not yet passed: entity
decoding, and some of the rules for link reference definitions and HTML
blocks. That list only ever shrinks.

Everything is a pure function of the text.

## Tests

From this directory:

```
clojure -M:test -e "(require 'co.fwoar.markdown-spec-test) (clojure.test/run-tests 'co.fwoar.markdown-spec-test)"
```
