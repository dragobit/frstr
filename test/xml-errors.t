  $ forester init

  $ cat > trees/index.tree << EOF
  > \p{
  >   \<foo:bar>
  > }
  > EOF

  $ forester build
