  $ cd forests

  $ forester build
  error[config_error]: file forest.toml does not exist

  $ forester build eval-errors.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no eval-errors.toml file or directory
  [124]

  $ forester build missing-tree-dir.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no missing-tree-dir.toml file or directory
  [124]

  $ forester build missing-foreign-blob.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no missing-foreign-blob.toml file or directory
  [124]

  $ forester build parse-errors.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no parse-errors.toml file or directory
  [124]

  $ forester build transclusion-errors.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no transclusion-errors.toml file or directory
  [124]

  $ forester build xml-errors.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no xml-errors.toml file or directory
  [124]

  $ forester build unlinked-attributions.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no unlinked-attributions.toml file or directory
  [124]

  $ forester build latex-errors.toml
  Usage: forester build [--help] [--dev] [--emit-legacy-xml] [--no-theme]
         [OPTION]… [FOREST]
  forester: FOREST argument: no latex-errors.toml file or directory
  [124]
