  $ forester init

  $ cat > forest.toml << EOF
  > [forest]
  > trees = ["trees"]
  > assets = []
  > home = "index"
  > 
  > [[forest.foreign]]
  > route_locally = true
  > inlcude_in_manifest = true
  > path = "nonexistent"
  > EOF

  $ forester build
