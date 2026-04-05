  $ forester init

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
