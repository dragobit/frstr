  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/jonmsterling.tree <<EOF
  > \taxon{Person}
  > \title{Jon Sterling}
  > EOF

  $ cat > trees/rel.tree << EOF
  > \def\rel/accepted-or-refereed{jonmsterling.query.bibliography.accepted-or-refereed}
  > 
  > \execute\datalog{
  >  \rel/accepted-or-refereed ?X -: {\rel/has-tag ?X '{refereed}}
  > }
  > 
  > \execute\datalog{
  >  \rel/accepted-or-refereed ?X -: {\rel/has-tag ?X '{accepted}}
  > }
  > EOF

  $ cat > trees/paper.tree << EOF
  > \author{jonmsterling}
  > \tag{refereed}
  > \taxon{Reference}
  > \title{Some novel result}
  > EOF

  $ cat > trees/index.tree << EOF
  > \import{rel}
  > \query\datalog{
  >  ?X -:
  >    {\rel/has-author ?X @{jonmsterling}}
  >    {\rel/is-reference ?X}
  >    {\rel/accepted-or-refereed ?X}
  >  }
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
            <details open>
              <summary>
                <header>
                  <h1><span class="taxon"></span>https://www.my-great-forest.net/index/ <a class="slug" href="/index/index.html">[index]</a> </h1>
                  <div class="metadata">
                    <ul>
                      <li class="meta-item">
                        <address class="author">
                        </address>
                      </li>
                    </ul>
                  </div>
                </header>
              </summary>
              <section class="block">
                <details id="id856616167">
                  <summary>
                    <header>
                      <h1><span class="taxon">Reference </span>Some novel result <a class="slug" href="/paper/index.html">[paper]</a> </h1>
                      <div class="metadata">
                        <ul>
                          <li class="meta-item">
                            <address class="author">
                              <span class="link local">
                                <a href="/jonmsterling/index.html">
  Jon Sterling                              </a>
                              </span>
                            </address>
                          </li>
                        </ul>
                      </div>
                    </header>
                  </summary>
                </details>
              </section>
            </details>
          </section>
        </article>
      </div>
    </body>
  </html>
