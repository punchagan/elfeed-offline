module AT = Elfeed_offline_web.Article_text

let rec node_of_soup n =
  match Soup.element n with
  | Some el ->
    let attrs = Soup.fold_attributes (fun acc k v -> (k, v) :: acc) [] el in
    let children = Soup.children el |> Soup.to_list |> List.map node_of_soup in
    AT.Element { tag = Soup.name el; attrs; children }
  (* Gives an empty string for comments *)
  | None -> AT.Text (String.concat "" (Soup.texts n))
;;

let paragraphs html =
  Soup.parse html
  |> Soup.children
  |> Soup.to_list
  |> List.map node_of_soup
  |> AT.paragraphs
;;

(* name, HTML, the paragraphs to read *)
let cases =
  [ "paragraphs", "<p>One.</p><p>Two.</p>", [ "One."; "Two." ]
  ; "inline tags", "<p>It's <em>very</em> <b>good</b>.</p>", [ "It's very good." ]
  ; "inline code stays", "<p>Run <code>ls</code> now.</p>", [ "Run ls now." ]
  ; "comments are skipped", "<p><!-- Tags: a, b --></p><p>One.</p>", [ "One." ]
  ; "text without a paragraph", "One <b>big</b> thing.", [ "One big thing." ]
  ; "newlines become spaces", "<p>\nOne\n  two.\n</p>", [ "One two." ]
  ; "non-breaking spaces", "<p>One&nbsp;two.</p><p>&nbsp;</p>", [ "One two." ]
  ; "nothing to read", "<p> </p><hr><div></div>", []
  ; "a comma at the end stays", "<p>One,</p><p>Two.</p>", [ "One,"; "Two." ]
  ; "line breaks become spaces", "<p>One,<br>two.</p>", [ "One, two." ]
  ; "article inside a div", "<div><p>One.</p><p>Two.</p></div>", [ "One."; "Two." ]
  ; ( "text next to paragraphs"
    , "<div>One.<p>Two.</p>Three.</div>"
    , [ "One."; "Two."; "Three." ] )
  ; ( "quotes"
    , "<blockquote><p>One.</p><p>Two.</p></blockquote>"
    , [ "Quote:"; "One."; "Two."; "End quote." ] )
  ; ( "comment after a quote"
    , "<p>She said:</p><blockquote>One.</blockquote><p>I agree.</p>"
    , [ "She said:"; "Quote:"; "One."; "End quote."; "I agree." ] )
  ; ( "loose text before a quote"
    , "<div>She said:<blockquote>One.</blockquote></div>"
    , [ "She said:"; "Quote:"; "One."; "End quote." ] )
  ; ( "quote in a quote"
    , "<blockquote><blockquote>One.</blockquote>Two.</blockquote>"
    , [ "Quote:"; "Quote:"; "One."; "End quote."; "Two."; "End quote." ] )
  ; "empty quote", "<p>One.</p><blockquote> </blockquote>", [ "One." ]
  ; "scripts and styles", "<script>a()</script><style>b {}</style><p>One.</p>", [ "One." ]
  ; ( "embeds"
    , "<p>One.<iframe>Not supported</iframe></p>"
    , [ "One."; "Skipped embedded content." ] )
  ; ( "videos"
    , "<p>One.</p><video>Your browser does not support video.</video><p>Two.</p>"
    , [ "One."; "Skipped a video."; "Two." ] )
  ; ( "audio"
    , "<p>One <audio>Not supported</audio> two.</p>"
    , [ "One."; "Skipped an audio clip."; "two." ] )
    (* Most SVGs in articles are icons. One that means something should say what
       it is, for screen readers. *)
  ; "svg without a description", "<p>One.<svg><path d='M0 0'/></svg></p>", [ "One." ]
  ; ( "svg with a title"
    , "<p>One.<svg><title>A chart</title><path d='M0 0'/></svg> Two.</p>"
    , [ "One. A chart. Two." ] )
  ; ( "svg with a label"
    , "<p>One.<svg aria-label='A chart'><path d='M0 0'/></svg> Two.</p>"
    , [ "One. A chart. Two." ] )
  ; "a line of code", "<pre><code>let x = 1\n</code></pre>", [ "Skipped a line of code." ]
  ; ( "lines of code"
    , "<p>Run:</p><pre><code><span>let</span> x = 1\n\n\
       let y = 2\n\
       </code></pre><p>One.</p>"
    , [ "Run:"; "Skipped 2 lines of code."; "One." ] )
  ; "empty code block", "<p>One.</p><pre>\n</pre>", [ "One." ]
  ; "code with line breaks", "<pre>ls<br>cd</pre>", [ "Skipped 2 lines of code." ]
  ; "paragraphs end with a stop", "<h2>Setup</h2><p>One.</p>", [ "Setup."; "One." ]
  ; "unless they end with punctuation", "<h2>Why?</h2>", [ "Why?" ]
  ; "list items", "<ul>\n<li>One</li>\n<li>Two!</li>\n</ul>", [ "One."; "Two!" ]
  ; ( "nested lists"
    , "<ul><li>Fruit<ul><li>Apple</li></ul></li></ul>"
    , [ "Fruit."; "Apple." ] )
  ; ( "list item with a paragraph, line break and URL"
    , {|<ul><li><p>A talk, Feb 5<br /><a href="https://example.com/a">https://example.com/a</a></p></li></ul>|}
    , [ "A talk, Feb 5 link to example.com." ] )
  ; ( "tables are read row by row"
    , "<table><thead><tr><th>Model</th><th>Cost</th></tr></thead> \
       <tbody><tr><td>Small</td> <td>$2.40</td></tr></tbody></table>"
    , [ "Model, Cost."; "Small, $2.40." ] )
  ; ( "table cells with paragraphs"
    , "<table><tr><td><p>One.</p><p>Two.</p></td><td><p>Three</p></td></tr></table>"
    , [ "One. Two. Three." ] )
  ; ( "code in a table"
    , "<table><tr><td>Run</td><td><pre>ls\ncd</pre></td></tr></table>"
    , [ "Run, Skipped 2 lines of code." ] )
  ; ( "URL in a table"
    , {|<table><tr><td>Site</td><td><a href="https://example.com/a">https://example.com/a</a></td></tr></table>|}
    , [ "Site, link to example.com." ] )
  ; ( "image in a table"
    , {|<table><tr><td><img alt="A cat" src="a.jpg"></td><td>Meow</td></tr></table>|}
    , [ "A cat. Meow." ] )
  ; ( "line break in a table"
    , "<table><tr><td>One<br>two</td><td>Three</td></tr></table>"
    , [ "One two, Three." ] )
  ; ( "empty table cells"
    , "<table><tr><td></td><td>One</td><td> </td><td>Two</td><td></td></tr></table>"
    , [ "One, Two." ] )
  ; ( "table caption"
    , "<table><caption>Costs</caption><tr><td>One</td></tr></table>"
    , [ "Costs."; "One." ] )
  ; ( "loose sentence between paragraphs"
    , "<p>One.</p>\nThe <code>ls</code> tool.\n<p>Two.</p>"
    , [ "One."; "The ls tool."; "Two." ] )
  ; "image with alt", {|<p><img alt="A red cat" src="a.jpg"></p>|}, [ "A red cat." ]
  ; "image with title", {|<p><img title="A red cat" src="a.jpg"></p>|}, [ "A red cat." ]
  ; ( "alt is used before title"
    , {|<p><img alt="A cat" title="Hi" src="a.jpg"></p>|}
    , [ "A cat." ] )
  ; ( "title is used if alt is empty"
    , {|<p><img alt="" title="A cat" src="a.jpg"></p>|}
    , [ "A cat." ] )
  ; ( "image next to text"
    , {|<p>One.<img alt="A cat." src="a.jpg">Two.</p>|}
    , [ "One. A cat. Two." ] )
  ; ( "image with a caption"
    , {|<figure><img alt="A cat" src="a.jpg"><figcaption>My cat</figcaption></figure>|}
    , [ "A cat."; "My cat." ] )
  ; "image with neither", {|<p><img src="a.jpg"></p><p>One.</p>|}, [ "One." ]
  ; ( "link with text"
    , {|<p>See <a href="https://example.com/a">my long post</a>.</p>|}
    , [ "See my long post." ] )
  ; ( "link with a URL as text"
    , {|<p><a href="https://example.com/a/b?c=1">https://example.com/a/b?c=1</a></p>|}
    , [ "link to example.com." ] )
  ; ( "link to a www site"
    , {|<p><a href="https://www.example.com/">https://www.example.com/</a></p>|}
    , [ "link to example.com." ] )
  ; ( "URL in brackets"
    , {|<p>A book (<a href="http://example.com/a">http://example.com/a</a>). Out now.</p>|}
    , [ "A book (link to example.com). Out now." ] )
  ; ( "URL at the end of a sentence"
    , {|<p>See <a href="https://example.com/a">https://example.com/a</a>.</p>|}
    , [ "See link to example.com." ] )
  ; ( "image in a link"
    , {|<p><a href="https://example.com/a"><img alt="A red cat" src="a.jpg"></a></p>|}
    , [ "A red cat." ] )
    (* Left alone on purpose: there was one of these in 500 real entries, and
       finding them in text means dealing with the punctuation around them *)
  ; ( "bare URLs aren't shortened"
    , "<p>See https://example.com/a now.</p>"
    , [ "See https://example.com/a now." ] )
  ; ( "URL with spaces around it"
    , "<p>See <a> https://example.com/a </a> now.</p>"
    , [ "See link to example.com now." ] )
  ; ( "URL in a heading"
    , "<h2><a>https://example.com/a</a></h2><p>One.</p>"
    , [ "link to example.com."; "One." ] )
  ; ( "not URLs"
    , "<p>Use a runtime, e.g. Node.js, and/or Deno.</p>"
    , [ "Use a runtime, e.g. Node.js, and/or Deno." ] )
  ]
;;

let test_paragraphs =
  List.map
    (fun (name, html, expected) ->
       Alcotest.test_case name `Quick (fun () ->
         let actual = paragraphs html in
         Alcotest.(check (list string)) html expected actual))
    cases
;;

(* name, title, the article's paragraphs, the paragraphs to read *)
let with_title_cases =
  [ "title is added", "My post", [ "One."; "Two." ], [ "My post."; "One."; "Two." ]
  ; "title with its own punctuation", "Is this it?", [ "One." ], [ "Is this it?"; "One." ]
  ; ( "article starts with the title"
    , "My post"
    , [ "My post."; "One." ]
    , [ "My post."; "One." ] )
  ; ( "whitespace in the title"
    , " My\n  post\xc2\xa0two "
    , [ "My post two."; "One." ]
    , [ "My post two."; "One." ] )
    (* Like the releases and tools on simonwillison.net *)
  ; ( "label before the title"
    , "llm-anthropic 0.32"
    , [ "Release: llm-anthropic 0.32."; "One." ]
    , [ "Release: llm-anthropic 0.32."; "One." ] )
  ; ( "sentence starting with the title"
    , "Rust"
    , [ "Rust is a language." ]
    , [ "Rust."; "Rust is a language." ] )
  ; ( "sentence ending with the title"
    , "Rust"
    , [ "I like Rust." ]
    , [ "Rust."; "I like Rust." ] )
  ; ( "title later in the article"
    , "My post"
    , [ "By Jane."; "My post." ]
    , [ "My post."; "By Jane."; "My post." ] )
  ; "no title", "", [ "One." ], [ "One." ]
  ; "blank title", " \n", [ "One." ], [ "One." ]
  ; "empty article", "My post", [], [ "My post." ]
  ; "no title or article", "", [], []
  ]
;;

let test_with_title =
  List.map
    (fun (name, title, paragraphs, expected) ->
       Alcotest.test_case name `Quick (fun () ->
         let actual = AT.with_title ~title paragraphs in
         Alcotest.(check (list string)) title expected actual))
    with_title_cases
;;
