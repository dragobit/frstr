  $ forester init
  note: Created directory trees
  note: Created directory assets
  note: Created file forest.toml
  note: Created file .gitignore
  note: Created file assets/.gitkeep
  note: Created file trees/index.tree
  note: Initialized forest, try editing `trees/index.tree` and running `forester build`. Afterwards, you can open `output/index.html` in your browser to view your forest.

  $ cat > trees/index.tree << EOF
  > \title{Hello world}
  > EOF

  $ cat > assets/hello.txt << EOF
  > Hello
  > EOF

  $ cat > trees/index.tree << EOF
  > \<html:pre>{\route-asset{assets/hello.txt}}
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
              <pre xmlns:html="http://www.w3.org/1999/xhtml">/bafkrmig7e23kb5i6k7hr2lpxnfynqvnq7yb2ipf6ajbwkgysm6b6r5napm.txtindex.html</pre>
            </details>
          </section>
        </article>
      </div>
    </body>
  </html>

  $ [[ ! -f output/bafkrmig7e23kb5i6k7hr2lpxnfynqvnq7yb2ipf6ajbwkgysm6b6r5napm.txt ]]  || printf "File exists"
  File exists
