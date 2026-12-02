namespace FuncyDown
open System
open FParsec
open FuncyDown.Element

type UserState = unit
type Parser<'t> = Parser<'t, UserState>

module String =
    let emptyToOption s = if String.IsNullOrEmpty s then None else Some s

module ParserHelpers =
    // https://www.quanttec.com/fparsec/tutorial.html#fs-value-restriction
    
    let ws0 : Parser<_> = spaces 
    let empty : Parser<_> = ws0.>>.eof
    
    let manyCharsBetween popen pclose pchar = popen >>? manyCharsTill pchar pclose
    let anyStringBetween popen pclose = manyCharsBetween popen pclose anyChar
    let indents : Parser<_> = many (satisfy (fun c -> c = '\t'))
    let dblNewline : Parser<_> = (newline.>>newline) |>> ignore

module ElementParser =
    open ParserHelpers
    let horizontalRule : Parser<_> =
        let s =  "---"
        (skipString s)>>?newlineReturn HorizontalRule
    let blockQuote : Parser<_> = (skipString ">")>>.ws0>>.restOfLine true |>> BlockQuote

    let blockCode : Parser<_> =
        let codeQuotes = skipString "```"
        let codeQuotesAndNewLine =
             (newline >>? skipString "```" .>>? newline)
             <|> (newline >>? skipString "```")
             <|> (skipString "```" .>>? newline)
             <|> (skipString "```")

        let lang = manyCharsTill anyChar newline
        let code = manyCharsTill anyChar codeQuotesAndNewLine
        let langAndCodeStrings = codeQuotes >>? lang .>>. code
        
        let toLang s = String.emptyToOption s
        let toCode (langS, codeS) = { Language = (toLang langS); Code = codeS }
        langAndCodeStrings |>> (toCode >> BlockCode)

    let inlineCode : Parser<_> =
        let codeQuotes = skipString "`"
        let code = manyCharsTill anyChar codeQuotes
        let toCode s = { Language = None; Code = s }
        codeQuotes >>. code |>> (toCode >> InlineCode)
    
    let image : Parser<_> =
        let alt = skipString "![" >>. manyCharsTill anyChar (skipChar ']')
        let src = skipChar '(' >>. manyCharsTill anyChar (skipChar ')') |>> fun s -> (s,String.Empty)
        let srcAndTitle = (skipChar '(' >>. manyCharsTill anyChar (skipString " \""))
                          .>>.(manyCharsTill anyChar (skipChar '"' >>. ws0 >>. skipChar ')'))
        let toTitle s = String.emptyToOption s
        pipe2 alt (attempt srcAndTitle <|> src) (fun a (tar,tit) -> Image { AltText = a;  Target = tar; Title = toTitle tit})
            
    let link : Parser<_> =
        let alt = skipString "[" >>. manyCharsTill anyChar (skipChar ']')
        let src = skipChar '(' >>. manyCharsTill anyChar (skipChar ')') |>> fun s -> (s,String.Empty)
        let srcAndTitle = (skipChar '(' >>. manyCharsTill anyChar (skipString " \""))
                          .>>.(manyCharsTill anyChar (skipChar '"' >>. ws0 >>. skipChar ')'))
        let toTitle s = String.emptyToOption s
        pipe2 alt (attempt srcAndTitle <|> src) (fun a (tar,tit) -> Link { Text = a;  Target = tar; Title = toTitle tit})
    
    // A list item line: leading indent (spaces/tabs), a marker, then the rest of the line.
    // The list ends at the first line that does not match (blank line, heading, fence, paragraph text, ...).
    let private listIndent : Parser<int> =
        many (satisfy (fun c -> c = ' ' || c = '\t'))
        |>> (List.sumBy (fun c -> if c = '\t' then 4 else 1))

    let private unorderedMarker : Parser<unit> =
        (skipAnyOf "*-+" >>? skipChar ' ')

    let private orderedMarker : Parser<unit> =
        (skipMany1Satisfy isDigit >>? skipString ". ")

    let private listItem (marker : Parser<unit>) : Parser<int * string> =
        attempt (listIndent .>>. (marker >>. restOfLine true))

    // Map raw indent widths onto nesting levels (0 = top level) so that 2, 3 or 4 spaces, or tabs, all work.
    let private toLevels (items : (int * string) list) =
        let rec go (stack : int list) acc items =
            match items with
            | [] -> List.rev acc
            | (width, text) :: rest ->
                let stack' =
                    match stack with
                    | [] -> [ width ]
                    | _ ->
                        let kept = stack |> List.skipWhile (fun w -> w > width)
                        match kept with
                        | top :: _ when top = width -> kept
                        | _ -> width :: kept
                let level = List.length stack' - 1
                go stack' ({ Text = text; Intend = level } :: acc) rest
        go [] [] items

    let list : Parser<_> =
        let anyMarker = unorderedMarker <|> orderedMarker
        let build kind first =
            (many (listItem anyMarker))
            |>> fun rest -> kind (toLevels ((0, first) :: rest)) // first item always opens level 0
        let ordered = (attempt (orderedMarker >>. restOfLine true)) >>= build OrderedList
        let unordered = (attempt (unorderedMarker >>. restOfLine true)) >>= build UnorderedList
        ordered <|> unordered

    let text : Parser<_> =
        // Consume only up to the next possible element boundary. (It used to consume to eof, which
        // swallowed every element after the first line no other parser recognised.)
        let breakAt = [| '\n';'*'|]
        (many1Chars (noneOf breakAt) |>> Text)
        <|> (restOfLine true |>> Text)
        
    let newline : Parser<_> = newline |>> fun _ -> Text (Environment.NewLine)
    
    let strikethrough : Parser<_> =
        let doubleTilde = (pstring "~~")
        anyStringBetween doubleTilde doubleTilde |>> StrikeThrough
        
    let strongEmphasis : Parser<_> =
        let doubleTilde = (pstring "**")
        anyStringBetween doubleTilde doubleTilde |>> StrongEmphasis
        
    let emphasis : Parser<_> =
        let doubleTilde = (pstring "*")
        anyStringBetween doubleTilde doubleTilde |>> Emphasis
        
    let paragraph : Parser<_> =
        let p = manyCharsTill anyChar dblNewline
        attempt (p |>> Paragraph)
        
    let private header hashes size : Parser<_> =
        (anyStringBetween (pstring $"{hashes} ") (dblNewline))
        |>> fun s -> Header { Size = size; Text = s }
    let h1 = header "#" H1
    let h2 = header "##" H2
    let h3 = header "###" H3
    let h4 = header "####" H4
    let h5 = header "#####" H5
    let h6 = header "######" H6
    let elements = choice
                       [
                         horizontalRule
                         blockQuote
                         blockCode
                         inlineCode
                         image
                         link
                         list
                         strikethrough
                         strongEmphasis
                         emphasis
                         newline
                         h1;h2;h3;h4;h5;h6
                         paragraph
                         // text must be last
                         text
                       ] <?> "Markdown elements parser"
    let markdownParser = (manyTill elements eof) <?> "Markdown parser"

module Document =
    open System.Diagnostics
    open FuncyDown.Document
    open FParsec
    let parse (markdown : string) : Document =
        if String.IsNullOrEmpty markdown then
            { Elements = List.empty }
        else
            let parser = ElementParser.markdownParser
            match (run parser markdown) with
            | Success (xs,_,_) -> { Elements = xs }
            | Failure (errorMsg,error,state) ->
                Debug.WriteLine("ERROR: " + error.ToString())
                Debug.WriteLine("USER STATE: " + string state)
                
                errorMsg |> failwith errorMsg
        