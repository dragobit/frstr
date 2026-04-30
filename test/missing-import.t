  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.
  $ cat > trees/index.tree << EOF
  > \import{foo}
  > EOF
  $ forester build
  error: Unresolved import
      ┌─ $TESTCASE_ROOT/trees/index.tree:1:2
    1 │  \import{foo}
      │   ^^^^^^^^^^^ No file foo.tree found.
  [1]
