Dear Kento,

I'm beginning to evaluate the state of this branch for its eventually merger
into main. I will collect here the bugs that I notice, which you can remove
once they are fixed or otherwise invalidated.

- [ ] Static renderer: In References/bibliography section, "Reference" taxon
  appears on every item. I believe in the previous version we did some kind of
  special case to avoid this. Not sure what's best.

- [ ] Static renderer: In transclusions of trees that have taxons, there is no
  period between the taxon and the title.

- [ ] \transclude/toc flag within transcluded tree is not respected in parent. For example, my blog page (https://www.jonmsterling.com/007W/) rightly doesn't have a table of contents, but my home page (which transcludes the blog) does. 

- [ ] Language server crashes immediately when you start typing.

    2026-05-16T14:29:38.517 helix_lsp::transport [ERROR] forester-lsp err <- "Fatal error: exception File \"lib/language_server/Did_change.ml\", line 23, characters 12-18: Assertion failed\n"


- [ ] queries.t cram test is flaky: depends on Hashtbl.hash, which is
  apparently not stable across different machines or runs (not sure which)
