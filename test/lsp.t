  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \title{hello
  > EOF

  $ nvim --headless --clean -l lsp_driver.lua
  {
    column = 0,
    line = 2,
    message = "parse error",
    severity = 1
  }
