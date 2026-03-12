  $ parse_forester_config configs/correct.toml

  $ parse_forester_config configs/missing-fields.toml
  warning: option [forest.trees] not set, using default [trees]
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index

  $ parse_forester_config configs/uninterpreted-fields.toml
  warning: These configuration options are unknown: forest.unknown

  $ parse_forester_config configs/nonexistent.toml
  error[io_error]: configs/nonexistent.toml: No such file or directory
