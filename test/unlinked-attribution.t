  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \author{Kento}
  > EOF

  $ forester build
  error: Unlinked attribution
      ┌─ $TESTCASE_ROOT/trees/index.tree:1:8
    1 │  \author{Kento}
      │         ^^^^^^^ Expected valid URI in attribution. Use `\author/literal` instead if you intend an unlinked attribution.
  Success!
