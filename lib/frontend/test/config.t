  $ parse_forester_config configs/correct.toml

  $ parse_forester_config configs/missing-fields.toml
  warning: option [forest.trees] not set, using default [trees]
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  error[config_error]: directory trees does not exist

  $ parse_forester_config configs/uninterpreted-fields.toml
  warning[config_error]: unknown options forest.unknown

  $ parse_forester_config configs/nonexistent.toml
  error[config_error]: file configs/nonexistent.toml does not exist
