  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \transclude{foo}
  > EOF

  $ cat > trees/broken-link.tree << EOF
  > \p{[I am pointing nowhere](foo)}
  > EOF

  $ cat > trees/unlinked-attribution.tree << EOF
  > \author{unknown}
  > EOF

  $ cat > trees/unlinked-tag.tree << EOF
  > \tag{foo}
  > EOF


  $ forester build
  warning: Broken link https://www.my-great-forest.net/foo/
      ┌─ $TESTCASE_ROOT/trees/broken-link.tree:1:4
    1 │  \p{[I am pointing nowhere](foo)}
      │     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ This tree was not found
  error: Unlinked attribution
      ┌─ $TESTCASE_ROOT/trees/unlinked-attribution.tree:1:8
    1 │  \author{unknown}
      │         ^^^^^^^^^ Expected valid URI in attribution. Use `\author/literal` instead if you intend an unlinked attribution.
  warning: Broken transclusion https://www.my-great-forest.net/foo/
      ┌─ $TESTCASE_ROOT/trees/index.tree:1:12
    1 │  \transclude{foo}
      │             ^^^^^ This tree was not found
  Success!
