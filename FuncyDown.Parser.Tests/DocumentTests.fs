module DocumentTests

open System
open FuncyDown.Document
open Xunit
open Swensen.Unquote

let text = "Some text"

let testRoundTrip doc =
    let expected = doc
    let md = expected |> asString
    let actual = parse md
    Assert.Equal(expected, actual)


[<Fact>]
let ``Empty md is empty document`` () =
    let expected = emptyDocument
    testRoundTrip expected

[<Fact>]
let ``Newline`` () =
    let expected = emptyDocument |> addNewline
    testRoundTrip expected
    
[<Fact>]
let ``Horizontal rule`` () =
    let expected = emptyDocument |> addHorizontalRule
    testRoundTrip expected
    
[<Fact>]
let ``BlockQuote text`` () =
    let expected = emptyDocument |> addBlockQuote text
    testRoundTrip expected
  
[<Fact>]
let ``BlockCode without lang`` () =
    let expected = emptyDocument |> addBlockCode { Language = None; Code = """printfn "Hello world!" """ }
    testRoundTrip expected
    
[<Fact>]
let ``BlockCode with lang`` () =
    let expected = emptyDocument |> addBlockCode { Language = Some "fsharp"; Code = """printfn "Hello world!" """ }
    testRoundTrip expected
       
[<Fact>]
let ``InlineCode`` () =
    let expected = emptyDocument |> addInlineCode { Language = None; Code = """printfn "Hello world!" """ }
    testRoundTrip expected
        
[<Fact>]
let ``Image with no title`` () =
    let expected = emptyDocument |> addImage { AltText = "some alt"; Target = "/some/target"; Title = None }
    testRoundTrip expected
           
[<Fact>]
let ``Image with title`` () =
    let expected = emptyDocument |> addImage { AltText = "some alt"; Target = "/some/target"; Title = Some "A title" }
    testRoundTrip expected
          
[<Fact>]
let ``Link with no title`` () =
    let expected = emptyDocument |> addLink { Text = "some alt"; Target = "/some/target"; Title = None }
    testRoundTrip expected
           
[<Fact>]
let ``Link with title`` () =
    let expected = emptyDocument |> addLink { Text = "some alt"; Target = "/some/target"; Title = Some "A title" }
    testRoundTrip expected
              
[<Fact>]
let ``Unordered list no indents`` () =
    let expected = emptyDocument |> addUnorderedList [
        { Text = "one"; Intend = 0 }
        { Text = "two"; Intend = 0 }
    ]
    testRoundTrip expected
                  
[<Fact>]
let ``Unordered list with indents`` () =
    let expected = emptyDocument |> addUnorderedList [
        { Text = "one.1"; Intend = 0 }
        { Text = "one.2"; Intend = 0 }
        { Text = "two.1"; Intend = 1 }
        { Text = "two.2"; Intend = 1 }
    ]
    testRoundTrip expected
                  
[<Fact>]
let ``Ordered list no indents single`` () =
    let expected = emptyDocument |> addOrderedList [
        { Text = "one"; Intend = 0 }
    ]
    testRoundTrip expected
                      
[<Fact>]
let ``Ordered list no indents`` () =
    let expected = emptyDocument |> addOrderedList [
        { Text = "one"; Intend = 0 }
        { Text = "two"; Intend = 0 }
    ]
    testRoundTrip expected
                  
[<Fact>]
let ``Ordered list with indents`` () =
    let expected = emptyDocument |> addOrderedList [
        { Text = "one.1"; Intend = 0 }
        { Text = "one.2"; Intend = 0 }
        { Text = "two.1"; Intend = 1 }
        { Text = "two.2"; Intend = 1 }
    ]
    testRoundTrip expected
    
[<Fact>]
let ``Strikethrough`` () =
    let expected = emptyDocument |> addStrikeThrough text
    testRoundTrip expected
    
[<Fact>]
let ``Strong emphasis`` () =
    let expected = emptyDocument |> addStrongEmphasis text
    testRoundTrip expected
    
[<Fact>]
let ``Emphasis`` () =
    let expected = emptyDocument |> addEmphasis text
    testRoundTrip expected
    
[<Fact>]
let ``Text with words`` () =
    let expected = emptyDocument |> addText text
    testRoundTrip expected
       
[<Fact>]
let ``Paragraph`` () =
    let expected = emptyDocument |> addParagraph text
    testRoundTrip expected
     
[<Fact(Skip = "Not implemented yet")>]
let ``Table`` () =
    let expected = emptyDocument |> addTable [] []
    testRoundTrip expected
         
[<Fact>]
let ``Heading 1`` () =
    let expected = emptyDocument |> addH1 text
    testRoundTrip expected
          
[<Fact>]
let ``Heading 2`` () =
    let expected = emptyDocument |> addH2 text
    testRoundTrip expected
          
[<Fact>]
let ``Heading 3`` () =
    let expected = emptyDocument |> addH3 text
    testRoundTrip expected
          
[<Fact>]
let ``Heading 4`` () =
    let expected = emptyDocument |> addH4 text
    testRoundTrip expected
          
[<Fact>]
let ``Heading 5`` () =
    let expected = emptyDocument |> addH5 text
    testRoundTrip expected
          
[<Fact>]
let ``Heading 6`` () =
    let expected = emptyDocument |> addH6 text
    testRoundTrip expected


module NestedListRegression =
    open FuncyDown.Element

    let private elems md = (parse md).Elements
    let private isHeader size t e = (e = Header { Size = size; Text = t })
    let private isCode lang code e = (e = BlockCode { Language = Some lang; Code = code })
    let private noSwallow (els : Element list) =
        not (els |> List.exists (function Text t when t.Contains "```" || t.Contains "## " -> true | _ -> false))

    [<Fact>]
    let ``Nested bullet list does not swallow rest of document`` () =
        let els = elems "# A\n\n## B\n\n- item\n  - nested\n\n```bash\nx\n```\n\n## C\n\n```bash\ny\n```\n"
        Assert.True(noSwallow els, sprintf "%A" els)
        Assert.True(els |> List.exists (isHeader H1 "A"), sprintf "%A" els)
        Assert.True(els |> List.exists (isCode "bash" "x"), sprintf "%A" els)
        Assert.True(els |> List.exists (isHeader H2 "C"), sprintf "%A" els)
        Assert.True(els |> List.exists (isCode "bash" "y"), sprintf "%A" els)

    [<Fact>]
    let ``Nested bullet list with 4 space indent`` () =
        let els = elems "## B\n\n- item\n    - nested\n\n```bash\nx\n```\n\n## C\n\n"
        Assert.True(noSwallow els, sprintf "%A" els)
        Assert.True(els |> List.exists (isCode "bash" "x"), sprintf "%A" els)
        Assert.True(els |> List.exists (isHeader H2 "C"), sprintf "%A" els)

    [<Fact>]
    let ``Nested ordered list with bullet child`` () =
        let els = elems "## B\n\n1. item\n   - x\n\n```bash\nx\n```\n\n## C\n\n"
        Assert.True(noSwallow els, sprintf "%A" els)
        Assert.True(els |> List.exists (isCode "bash" "x"), sprintf "%A" els)
        Assert.True(els |> List.exists (isHeader H2 "C"), sprintf "%A" els)

    [<Fact>]
    let ``Nested list directly followed by heading`` () =
        let els = elems "- item\n  - nested\n## C\n\ntext\n\n"
        Assert.True(noSwallow els, sprintf "%A" els)
        Assert.True(els |> List.exists (isHeader H2 "C"), sprintf "%A" els)

    [<Fact>]
    let ``List item containing fenced code block`` () =
        let els = elems "- item\n  ```bash\n  x\n  ```\n\n## C\n\n```bash\ny\n```\n"
        Assert.True(els |> List.exists (isHeader H2 "C"), sprintf "%A" els)
        Assert.True(els |> List.exists (isCode "bash" "y"), sprintf "%A" els)
