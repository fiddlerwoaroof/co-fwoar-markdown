# Specification examples

The conformance suites `co.fwoar.markdown` is tested against (`libs/markdown/test/co/fwoar/markdown_spec_test.cljc`).
Each example is a Markdown input and the exact HTML the specification gives for it.

- `commonmark-0.31.2.json` — the CommonMark specification's 652 examples, as published at
  <https://spec.commonmark.org/0.31.2/spec.json>. © John MacFarlane, CC-BY-SA 4.0.
- `gfm-0.29.json` — the examples of GitHub Flavored Markdown's extensions (tables,
  strikethrough, autolinks, task list items, the disallowed-HTML filter): those marked with an
  extension in `test/spec.txt` of <https://github.com/github/cmark-gfm>, and all of its
  `test/extensions.txt`, converted from the specification's example format to the same JSON
  shape (`→` read as a tab). © GitHub, Inc. and John MacFarlane, CC-BY-SA 4.0.

`expected-failures.edn` lists the examples `co.fwoar.markdown` does not pass yet. The test fails
when an example outside the list fails, and when a listed one passes (take it off the list).
