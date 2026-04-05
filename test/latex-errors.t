  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \figure{\tex{}{\omega}}
  > EOF

  $ forester build
  error: Encountered fatal LaTeX error: 
  
  	This is pdfTeX, Version 3.141592653-2.6-1.40.27 (TeX Live 2025/nixos.org) (preloaded format=latex)
  	 restricted \write18 enabled.
  	entering extended mode
  	(./job.tex
  	LaTeX2e <2025-06-01> patch level 1
  	L3 programming layer <2025-06-09>
  	
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/standalone/standalone.cls
  	Document Class: standalone 2025/02/22 v1.5a Class to compile TeX sub-files stan
  	dalone
  	
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/tools/shellesc.sty)
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/generic/iftex/ifluatex.sty
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/generic/iftex/iftex.sty))
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/xkeyval/xkeyval.sty
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/generic/xkeyval/xkeyval.tex
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/generic/xkeyval/xkvutils.tex
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/generic/xkeyval/keyval.tex))))
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/standalone/standalone.cfg)
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/base/article.cls
  	Document Class: article 2025/01/22 v1.4n Standard LaTeX document class
  	
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/base/size10.clo)))
  	(/nix/store/pfhnq4kqjwf6j4rd6fpin7svyb67kn9w-texlive-combined-2025-texmfdist/te
  	x/latex/l3backend/l3backend-dvisvgm.def)
  	No file job.aux.
  	! Missing $ inserted.
  	<inserted text> 
  	                $
  	l.4 \omega
  	          
  	No pages of output.
  	Transcript written on job.log.
  	
  
   while running `latex -halt-on-error -interaction=nonstopmode job.tex` in directory `./_tmp/418/`.
      ┌─ $TESTCASE_ROOT/trees/index.tree:1:10
    1 │  \figure{\tex{}{\omega}}
      │           ^^^ 
  Success!
