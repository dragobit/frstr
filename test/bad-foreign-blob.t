  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > bad << EOF
  > bad
  > EOF

  $ cat > forest.toml << EOF
  > [forest]
  > trees = ["trees"]
  > assets = []
  > home = "index"
  > 
  > [[forest.foreign]]
  > route_locally = true
  > inlcude_in_manifest = true
  > path = "bad"
  > EOF

  $ forester build
  error: Failed to parse foreign blob: expected JSON text (JSON value)
  [1]
