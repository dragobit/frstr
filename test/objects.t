  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \def\my-object{
  >   \object[self]{
  >     [method1]{
  >       \p{Hello method1}
  >     }
  >   }
  > }
  > \my-object#method1
  > EOF

  $ forester build
  Success!

  $ cat output/index/index.html
  <!DOCTYPE html>
  <html>
    <head>
      <meta http-equiv="content-type" content="text/html" charset="UTF-8">
      <meta name="viewport" content="width=device-width, initial-scale=1.0">
      <link rel="stylesheet" href="/style.css">
      <link rel="stylesheet" href="/katex.min.css">
      <script type="module" src="/min.js"></script>
      <title></title>
    </head>
    <body>
      <ninja-keys placeholder="Start typing a note title or ID"></ninja-keys>
      <header class="header">
        <nav class="nav">
        </nav>
      </header>
      <div id="grid-wrapper">
        <article>
          <section class="block">
            <details open><summary><header><h1><span class="taxon"></span>https://www.my-great-forest.net/index/ <a class="slug" href="/index/index.html">[index]</a> </h1><div class="metadata"><ul><li class="meta-item"><address class="author"></address></li></ul></div></header></summary>
        <p xmlns:html="http://www.w3.org/1999/xhtml">Hello method1</p>
      </details>
          </section>
        </article>
      </div>
    </body>
  </html>

Unfortunately, the error message here is pretty bad, since the error only
occurs when the top-level `extract_content` is called, to which the total range
is associated. Thus the error has as the location the entire file. I think
improving this will require rearchitecting the evaluator.

  $ cat > trees/index.tree << EOF
  > \def\my-object{
  >   \object[self]{
  >     [method1]{
  >       \p{Hello method1}
  >     }
  >   }
  > }
  > \patch{\my-object}[self]{
  >   [method1]{}
  > }
  > EOF

  $ forester build
  error[type_error]: mismatched type
      ┌─ $TESTCASE_ROOT/trees/index.tree:1:1
    1 │ ╭  \def\my-object{
    2 │ │    \object[self]{
    3 │ │      [method1]{
    4 │ │        \p{Hello method1}
      · │  
    7 │ │  }
    8 │ │  \patch{\my-object}[self]{
    9 │ │    [method1]{}
   10 │ │  }
      │ ╰───^ This is an object. Did you forget to bind this object to an identifier?
   11 │    
      = expected some content
  [1]
