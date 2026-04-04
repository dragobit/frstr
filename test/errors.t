  $ cd forests

  $ forester build
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  Success!

  $ forester build eval-errors.toml
  error[type_error]: mismatched type
      ┌─ $TESTCASE_ROOT/forests/eval-errors/index.tree:2:3
    1 │    \def\hello[name]{Hello, \name!}
    2 │    \p{
      │ ╭────^
    3 │ │    \hello
    4 │ │  }
      │ ╰──^ This is a function. Did you forget to provide some arguments?
    5 │    
      = expected some content
  error: Invalid date
      ┌─ $TESTCASE_ROOT/forests/eval-errors/invalid-date.tree:1:6
    1 │  \date{asdf}
      │       ^^^^^^ 
  error: unresolved identifier rel/has-taf
      ┌─ $TESTCASE_ROOT/forests/eval-errors/unresolved-ident.tree:2:4
    2 │    \rel/has-taf
      │     ^^^^^^^^^^^ 
      = Did you mean rel/has-tag?
  [1]

  $ forester build missing-tree-dir.toml
  error[config_error]: directory nonexistent does not exist

  $ forester build missing-foreign-blob.toml
  error[config_error]: file nonexistent does not exist

  $ forester build parse-errors.toml
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  error[parse_error]: parse error
      ┌─ $TESTCASE_ROOT/forests/parse-errors/index.tree:4:1
    4 │  
      │  ^ 
  [1]

  $ forester build transclusion-errors.toml
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  warning: Broken transclusion http://forest.local/foo/
      ┌─ $TESTCASE_ROOT/forests/transclusion-errors/index.tree:1:12
    1 │  \transclude{foo}
      │             ^^^^^ This tree was not found
  warning: Broken link http://forest.local/foo/
      ┌─ $TESTCASE_ROOT/forests/transclusion-errors/broken-link.tree:2:3
    2 │    [I am pointing nowhere](foo)
      │    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ This tree was not found
  Success!

  $ forester build xml-errors.toml
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  error: Unresolved XML namespace
      ┌─ $TESTCASE_ROOT/forests/xml-errors/index.tree:2:4
    2 │    \<foo:bar>
      │     ^^^^^^^^^ 
      = expected "foo" to resolve to an XML namespace
      = You may fix this by defining an XML namespace:
                 \xmlns:foo{...}
  [1]

  $ forester build unlinked-attributions.toml
  warning: option [forest.assets] not set, using default []
  warning: option [forest.home] not set, using default index
  error: Unlinked attribution
      ┌─ $TESTCASE_ROOT/forests/unlinked-attributions/index.tree:1:8
    1 │  \author{unknown}
      │         ^^^^^^^^^ Expected valid URI in attribution. Use `\author/literal` instead if you intend an unlinked attribution.
  Success!

  $ forester build latex-errors.toml
