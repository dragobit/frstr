  $ forester init
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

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
  error[config_error]: file nonexistent does not exist
