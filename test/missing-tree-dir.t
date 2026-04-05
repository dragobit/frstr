  $ cat > forest.toml << EOF
  > [forest]
  > trees = ["nonexistent"]
  > assets = []
  > home = "index"
  > EOF

  $ forester build
