  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF 
  > \def\hello[name]{Hello, \name!}
  > \p{\hello}
  > EOF

  $ cat > trees/invalid-date.tree << EOF
  > \date{asdf}
  > EOF

  $ cat > trees/unresolved-ident.tree << EOF
  > \p{\rel/has-taf}
  > EOF

  $ forester build
  error[type_error]: mismatched type
      ┌─ $TESTCASE_ROOT/trees/index.tree:2:3
    2 │  \p{\hello}
      │    ^^^^^^^^ This is a function. Did you forget to provide some arguments?
      = expected some content
  error: Invalid date
      ┌─ $TESTCASE_ROOT/trees/invalid-date.tree:1:6
    1 │  \date{asdf}
      │       ^^^^^^ 
  error: unresolved identifier rel/has-taf
      ┌─ $TESTCASE_ROOT/trees/unresolved-ident.tree:1:5
    1 │  \p{\rel/has-taf}
      │      ^^^^^^^^^^^ 
      = Did you mean rel/has-tag?
  [1]
