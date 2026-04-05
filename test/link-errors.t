  $ forester init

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

  TODO

  $ forester build
