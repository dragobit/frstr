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

- [x] Language server crashes upon opening an editor (Neovim, Helix). This doesn't happen if I run the language server from the command line, so I think the crash might be within the handshake or something.

- [x] Spurious "duplicate tree" warnings with a LaTeX-generated SVG file.

- [x] Broken link warnings for a single URL appear once-per-render, which can in practice means hundreds of times under transclusion.

- [x] Static renderer: when there are contributor attributions but no author attribution, there is a spurious comma before "with contributions from".

