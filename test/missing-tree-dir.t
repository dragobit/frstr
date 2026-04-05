  $ cat > forest.toml << EOF
  > [forest]
  > trees = ["nonexistent"]
  > assets = []
  > home = "index"
  > EOF

  $ forester build
  error[config_error]: directory nonexistent does not exist
