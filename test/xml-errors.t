  $ forester init
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \p{
  >   \<foo:bar>
  > }
  > EOF

  $ forester build
  error: Unresolved XML namespace
      ┌─ $TESTCASE_ROOT/trees/index.tree:2:4
    2 │    \<foo:bar>
      │     ^^^^^^^^^ 
      = expected "foo" to resolve to an XML namespace
      = You may fix this by defining an XML namespace:
                 \xmlns:foo{...}
  [1]
