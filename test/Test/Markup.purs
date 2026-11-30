module Test.Markup where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Date (exactDate)
import Data.Either (Either(..))
import Data.Enum (toEnum)
import Data.Maybe (Maybe(..), fromJust)
import Data.Newtype (unwrap)
import Data.Time (Time(..))
import Data.Tuple.Nested ((/\), type (/\))
import Effect.Aff (Aff)
import Partial.Unsafe (unsafePartial)

import Color (rgb) as Color

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

import StringParser (printParserError)

import Data.Text.Format as D
import Data.Text.Doc as Doc
import Data.Text.Output (perform) as O
import Data.Text.Output.Org (org) as O
import Data.Text.Output.Markdown (markdown) as O

import Report.Markup (RepMarkup(..))
import Report.Markup (parse, parse', render, toPlainText, plainText, fromPlainText, class MarkupCommand, collectCommands, commandToTag, expandCommands) as M


parsesTo :: String -> D.Tag -> Aff Unit
parsesTo src expected =
    case M.parse $ RepMarkup src of
        Left err -> fail $ "Failed to parse `" <> src <> "`: " <> printParserError err
        Right tag -> tag `shouldEqual` expected


-- | parses to the expected tag and renders back to the same source
roundTrips :: String -> D.Tag -> Aff Unit
roundTrips src expected = do
    src `parsesTo` expected
    unwrap (M.render expected) `shouldEqual` src


-- | parses to the expected tag and renders to the given (canonical) source
rendersAs :: String -> D.Tag -> String -> Aff Unit
rendersAs src expected canonical = do
    src `parsesTo` expected
    unwrap (M.render expected) `shouldEqual` canonical


seq :: Array D.Tag -> D.Tag
seq = D.Join D.Empty


p :: String -> D.Tag
p = D.Plain


moment :: Int -> Int -> Int -> Maybe (Int /\ Int) -> D.Moment
moment year month day mbTime = unsafePartial $ fromJust do
    date <- join $ exactDate <$> toEnum year <*> toEnum month <*> toEnum day
    time <- case mbTime of
        Just (hours /\ minutes) -> Just <$> (Time <$> toEnum hours <*> toEnum minutes <*> toEnum 0 <*> toEnum 0)
        Nothing -> Just Nothing
    pure $ D.Moment date time


stamp :: D.When -> Maybe String -> D.Moment -> Maybe D.Moment -> D.Tag
stamp when repeat from to = D.Stamp $ D.Timestamp { when, from, to, repeat : D.Repeater <$> repeat }


twoLines :: String
twoLines = """first line
second line"""


boldSpanningLines :: String
boldSpanningLines = """\b{first
second\nthird}"""


listWithWhitespace :: String
listWithWhitespace = """\list[num]{Header}{
    \item{first}
    \item{second \list[asterisk]{\item{nested}}}
}"""


tableWithWhitespace :: String
tableWithWhitespace = """\table{
    \head{Name}{Year}
    \row{Doom}{1993}
    \row{\i{Quake}}{1996}
}"""


codeBlock :: String
codeBlock = """\begin{code}[purescript]
main = do
  log "{}" -- \b{not bold} \n
  pure unit
\end{code}"""


verbatimBlock :: String
verbatimBlock = """before \begin{verbatim}
\{ anything \}
  \here
\end{verbatim} after"""


listEnvironment :: String
listEnvironment = """\begin{list}[num]{Header}
    \item{first}
    \item{\b{second}}
\end{list}"""


nestedListEnvironment :: String
nestedListEnvironment = """\begin{list}
    \item{first \begin{list}[asterisk]
        \item{nested}
    \end{list}}
    \item{second}
\end{list}"""


definitionsEnvironment :: String
definitionsEnvironment = """\begin{dl}
    \dt{a}{first}
    \dt{b}{second}
\end{dl}"""


-- | An extension command: `\task-id{42}` or `\task-id[done]{42}`
newtype TaskId = TaskId { id :: String, done :: Boolean }

derive newtype instance Eq TaskId
derive newtype instance Show TaskId

instance M.MarkupCommand TaskId where
    fromCommand { name : "task-id", option, args } =
        case option, NEA.toArray args of
            Nothing, [ id ] -> Just $ TaskId { id : M.plainText id, done : false }
            Just "done", [ id ] -> Just $ TaskId { id : M.plainText id, done : true }
            _, _ -> Nothing
    fromCommand _ = Nothing
    toCommand (TaskId { id, done }) =
        { name : "task-id", option : if done then Just "done" else Nothing, args : NEA.singleton $ p id }


orgTable :: String
orgTable = """\begin{table}
    | Name        | Year |
    |-------------+------|
    | \b{Doom}    | 1993 |
    | Quake \| II |      |
\end{table}"""


orgTableAligned :: String
orgTableAligned = """\begin{table}
| <l> | <r10>
| a   | 1
|-----+-----|
| b   | 2
| c   | 3
\end{table}"""


orgTableTwoHeaders :: String
orgTableTwoHeaders = """\begin{table}
| A |
| B |
|---|
| c |
\end{table}"""


tableEnvironment :: String
tableEnvironment = """\begin{table}
    \head{A}
    \row{1}
\end{table}"""


spec :: Spec Unit
spec =
    describe "`.rep` markup" do

        describe "text" do

            it "plain text" do
                """Batman & Robin #1: 50% off / 1/2 *not bold*""" `roundTrips` p "Batman & Robin #1: 50% off / 1/2 *not bold*"

            it "empty" do
                "" `roundTrips` D.Empty

            it "newlines in the source are line breaks" do
                rendersAs twoLines (seq [ p "first line", D.Newline, p "second line" ]) """first line\nsecond line"""

            it "explicit line break" do
                """first\nsecond \nabla""" `roundTrips` seq [ p "first", D.Newline, p "second ", D.Newline, p "abla" ]

            it "`\\n` with the braces is still a line break" do
                """a\n{b}""" `parsesTo` seq [ p "a", D.Newline, p "b" ]

            it "escapes" do
                """a \\ b \{c\} \\n""" `roundTrips` p "a \\ b {c} \\n"

            it "group without a command just groups" do
                """a {b \i{c}} d""" `parsesTo` seq [ p "a b ", D.Format D.Emphasis $ p "c", p " d" ]

            it "commands without the braces are a text" do
                """\foo bar \b \i[x] \foo""" `parsesTo` p """\foo bar \b \i[x] \foo"""

            it "lone backslash is a text" do
                """C:\ 1\2 end\""" `parsesTo` p """C:\ 1\2 end\"""

            it "extra closing brace is a text" do
                """a } b""" `parsesTo` p "a } b"

            it "unclosed brace fails" do
                case M.parse $ RepMarkup """\b{never closed""" of
                    Left _ -> pure unit
                    Right tag -> fail $ "Expected to fail, got: " <> show tag

        describe "inline formatting" do

            it "simple formats" do
                """\b{bold} \i{italic} \u{under} \s{strike} \mono{mono} \hl{high} H\sub{2}O x\sup{2}""" `roundTrips`
                    seq
                        [ D.Format D.Bold $ p "bold", p " "
                        , D.Format D.Emphasis $ p "italic", p " "
                        , D.Format D.Underline $ p "under", p " "
                        , D.Format D.Strikethrough $ p "strike", p " "
                        , D.Format D.Monospaced $ p "mono", p " "
                        , D.Format D.Highlight $ p "high", p " H"
                        , D.Format D.Sub $ p "2", p "O x"
                        , D.Format D.Sup $ p "2"
                        ]

            it "more simple formats" do
                """\blink{a}\inverse{b}\invisible{c}\verb{d}\fixed{e}\comment{f}""" `roundTrips`
                    seq
                        [ D.Format D.Blink $ p "a", D.Format D.Inverse $ p "b", D.Format D.Invisible $ p "c"
                        , D.Format D.Verbatim $ p "d", D.Format D.FixedWidth $ p "e", D.Format D.Comment $ p "f"
                        ]

            it "nested formats" do
                """\b{Zelda: \i{Tears} of the Kingdom}""" `roundTrips`
                    D.Format D.Bold (seq [ p "Zelda: ", D.Format D.Emphasis $ p "Tears", p " of the Kingdom" ])

            it "formats spanning lines" do
                boldSpanningLines `parsesTo` D.Format D.Bold (seq [ p "first", D.Newline, p "second", D.Newline, p "third" ])

            it "empty format" do
                """\b{}""" `roundTrips` D.Format D.Bold D.Empty

            it "link" do
                """see \link{https://example.com/a?b=c}{\b{the} site}""" `roundTrips`
                    seq [ p "see ", D.Format (D.Link $ D.Url "https://example.com/a?b=c") $ seq [ D.Format D.Bold $ p "the", p " site" ] ]

            it "colors, by hex or by CSS name" do
                """\fg{red}{alert} \bg{#ffcc00}{marked}""" `roundTrips`
                    seq [ D.Format (D.Fg $ Right $ Color.rgb 255 0 0) $ p "alert", p " ", D.Format (D.Bg $ Right $ Color.rgb 255 204 0) $ p "marked" ]

            it "colors having a CSS name are rendered with it" do
                rendersAs """\fg{#FF0000}{a}\bg{CornflowerBlue}{b}"""
                    (seq [ D.Format (D.Fg $ Right $ Color.rgb 255 0 0) $ p "a", D.Format (D.Bg $ Right $ Color.rgb 100 149 237) $ p "b" ])
                    """\fg{red}{a}\bg{cornflowerblue}{b}"""

            it "unknown colors are kept as they are" do
                """\fg{nocolor}{a}""" `roundTrips` D.Custom "fg" [ "arg1" /\ "nocolor" ] (p "a")

            it "inline code with and without the language" do
                """\code{x + 1} \code[purescript]{map f xs}""" `roundTrips`
                    seq
                        [ D.Format (D.Code $ D.ProgrammingLanguage "") $ p "x + 1", p " "
                        , D.Format (D.Code $ D.ProgrammingLanguage "purescript") $ p "map f xs"
                        ]

            it "headers" do
                """\h1{Title}\h3[intro]{Intro}""" `roundTrips`
                    seq [ D.Format (D.Header D.H1 Nothing) $ p "Title", D.Format (D.Header D.H3 $ Just $ D.Anchor "intro") $ p "Intro" ]

            it "quotes" do
                """\quote{a}\quote[Someone]{b}""" `roundTrips`
                    seq [ D.Format (D.Quote Nothing) $ p "a", D.Format (D.Quote $ Just $ D.QuoteOf "Someone") $ p "b" ]

            it "footnotes and references to them" do
                """\footnote{1}{note}\ref{other}{see}""" `roundTrips`
                    seq [ D.Format (D.Footnote $ D.FootnoteId $ Left 1) $ p "note", D.Format (D.LinkTo $ D.FootnoteId $ Right "other") $ p "see" ]

            it "definition" do
                """\define{\b{term}}{meaning}""" `roundTrips` D.Format (D.Define $ D.Term $ D.Format D.Bold $ p "term") (p "meaning")

            it "inline image" do
                """\iimg[width=16]{icon.png}{icon}""" `roundTrips`
                    D.Format (D.InlineImage (D.ImageParams { width : D.Px 16, height : D.Auto, caption : D.Caption "" }) $ D.Url "icon.png") (p "icon")

            it "LaTeX aliases are rendered with the short names" do
                rendersAs """\textbf{a}\emph{b}\texttt{c}\href{u}{d}"""
                    (seq [ D.Format D.Bold $ p "a", D.Format D.Emphasis $ p "b", D.Format D.Monospaced $ p "c", D.Format (D.Link $ D.Url "u") $ p "d" ])
                    """\b{a}\i{b}\mono{c}\link{u}{d}"""

            it "special characters in the arguments are escaped" do
                """\link{a\}b}{\{x\}}""" `roundTrips` D.Format (D.Link $ D.Url "a}b") (p "{x}")

        describe "blocks" do

            it "list" do
                """\list{\item{first}\item{\b{second}}}""" `roundTrips`
                    D.List D.Dash D.Empty [ p "first", D.Format D.Bold $ p "second" ]

            it "list with the bullet, the header, the nested list and the whitespace between the items" do
                rendersAs listWithWhitespace
                    (D.List D.Num (p "Header")
                        [ p "first"
                        , seq [ p "second ", D.List D.Asterisk D.Empty [ p "nested" ] ]
                        ])
                    """\list[num]{Header}{\item{first}\item{second \list[asterisk]{\item{nested}}}}"""

            it "list with something besides the items is kept as it is" do
                """\list{\item{a} b}""" `roundTrips` D.Custom "list" [] (seq [ D.Custom "item" [] $ p "a", p " b" ])

            it "definitions list" do
                """\dl{\dt{a}{first}\dt{b}{second}}""" `roundTrips`
                    D.DefList
                        [ D.TAndD $ D.Term (p "a") /\ D.Definition (p "first")
                        , D.TAndD $ D.Term (p "b") /\ D.Definition (p "second")
                        ]

            it "table with the header" do
                rendersAs tableWithWhitespace
                    (D.Table [ p "Name", p "Year" ] [ [ p "Doom", p "1993" ], [ D.Format D.Emphasis $ p "Quake", p "1996" ] ])
                    """\table{\head{Name}{Year}\row{Doom}{1993}\row{\i{Quake}}{1996}}"""

            it "`org`-like table" do
                rendersAs orgTable
                    (D.Table [ p "Name", p "Year" ] [ [ D.Format D.Bold $ p "Doom", p "1993" ], [ p "Quake | II", D.Empty ] ])
                    """\table{\head{Name}{Year}\row{\b{Doom}}{1993}\row{Quake | II}{}}"""

            it "`org`-like table with the alignment and the optional closing `|`" do
                orgTableAligned `parsesTo`
                    D.Table
                        [ D.Align D.Left $ p "a", D.Align D.Right $ p "1" ]
                        [ [ D.Align D.Left $ p "b", D.Align D.Right $ p "2" ]
                        , [ D.Align D.Left $ p "c", D.Align D.Right $ p "3" ]
                        ]

            it "`org`-like table with several header rows has no header" do
                orgTableTwoHeaders `parsesTo` D.Table [] [ [ p "A" ], [ p "B" ], [ p "c" ] ]

            it "`\\begin{table}` with `\\head` and `\\row` is still the usual table" do
                rendersAs tableEnvironment (D.Table [ p "A" ] [ [ p "1" ] ]) """\table{\head{A}\row{1}}"""

            it "table without the header" do
                """\table{\row{a}{b}}""" `roundTrips` D.Table [] [ [ p "a", p "b" ] ]

            it "images with and without the parameters and the caption" do
                """\img{a.png}\img[width=100,height=50]{b.png}{The \{caption\}}""" `roundTrips`
                    seq
                        [ D.Image (D.ImageParams { width : D.Auto, height : D.Auto, caption : D.Caption "" }) $ D.Url "a.png"
                        , D.Image (D.ImageParams { width : D.Px 100, height : D.Px 50, caption : D.Caption "The {caption}" }) $ D.Url "b.png"
                        ]

            it "wrong image parameters are kept as they are" do
                """\img[size=big]{a.png}""" `roundTrips` D.Custom "img" [ "option" /\ "size=big" ] (p "a.png")

            it "alignment, split, wrap, join" do
                """\left{a}\center{b}\right{c}\split{d}{e}\wrap{[}{]}{f}\join{, }{g}{h}""" `roundTrips`
                    seq
                        [ D.Align D.Left $ p "a", D.Align D.Center $ p "b", D.Align D.Right $ p "c"
                        , D.Split (p "d") (p "e")
                        , D.Wrap (p "[") (p "]") (p "f")
                        , D.Join (p ", ") [ p "g", p "h" ]
                        ]

            it "paragraphs and nesting" do
                """\para{a}{b}\nest{c}\nest[2]{d}{e}""" `roundTrips`
                    seq [ D.Para [ p "a", p "b" ], D.Nest (D.Indent 1) [ p "c" ], D.Nest (D.Indent 2) [ p "d", p "e" ] ]

            it "ids and classes" do
                """\id{top}{a}\class[block]{note}{b}""" `roundTrips`
                    seq [ D.WithId D.Inline (D.ChunkId "top") $ p "a", D.WithClass D.Block (D.ChunkClass "note") $ p "b" ]

            it "breaks" do
                """\hr{}\newpage{}\pagebreak{}\pagebreak[2]{}""" `roundTrips`
                    seq [ D.Hr, D.Newpage, D.Pagebreak Nothing, D.Pagebreak $ Just 2 ]

        describe "raw blocks" do

            it "code block takes everything as it is" do
                codeBlock `roundTrips`
                    D.Format (D.Code $ D.ProgrammingLanguage "purescript")
                        (p "main = do\n  log \"{}\" -- \\b{not bold} \\n\n  pure unit")

            it "verbatim block" do
                verbatimBlock `roundTrips`
                    seq [ p "before ", D.Format D.Verbatim $ p "\\{ anything \\}\n  \\here", p " after" ]

            it "single-line code block is rendered as the inline code" do
                rendersAs """\begin{code}x + 1\end{code}""" (D.Format (D.Code $ D.ProgrammingLanguage "") $ p "x + 1") """\code{x + 1}"""

            it "unclosed block is the unknown command" do
                """\begin{code} x""" `parsesTo` seq [ D.Custom "begin" [] $ p "code", p " x" ]

        describe "dates and scheduling" do

            it "date and date with time" do
                """\at{2024-05-01} \at{2024-05-01 10:30}""" `roundTrips`
                    seq
                        [ stamp D.At Nothing (moment 2024 5 1 Nothing) Nothing
                        , p " "
                        , stamp D.At Nothing (moment 2024 5 1 $ Just $ 10 /\ 30) Nothing
                        ]

            it "range" do
                """\at{2024-05-01 10:30}{2024-05-03}""" `roundTrips`
                    stamp D.At Nothing (moment 2024 5 1 $ Just $ 10 /\ 30) (Just $ moment 2024 5 3 Nothing)

            it "scheduling with the repeater and the warning" do
                """\scheduled[+1w]{2024-05-01 10:30}\deadline[.+1m -2d]{2024-05-03}\closed{2024-05-02 18:00}""" `roundTrips`
                    seq
                        [ stamp D.Scheduled (Just "+1w") (moment 2024 5 1 $ Just $ 10 /\ 30) Nothing
                        , stamp D.Deadline (Just ".+1m -2d") (moment 2024 5 3 Nothing) Nothing
                        , stamp D.Closed Nothing (moment 2024 5 2 $ Just $ 18 /\ 0) Nothing
                        ]

            it "`org`-like weekday and short hours are accepted" do
                rendersAs """\at{2024-05-01 Wed 9:05}""" (stamp D.At Nothing (moment 2024 5 1 $ Just $ 9 /\ 5) Nothing) """\at{2024-05-01 09:05}"""

            it "wrong dates and repeaters are kept as they are" do
                """\at{2024-13-01}\scheduled[weekly]{2024-05-01}""" `roundTrips`
                    seq
                        [ D.Custom "at" [] $ p "2024-13-01"
                        , D.Custom "scheduled" [ "option" /\ "weekly" ] $ p "2024-05-01"
                        ]

        describe "environments" do

            it "list" do
                rendersAs listEnvironment
                    (D.List D.Num (p "Header") [ p "first", D.Format D.Bold $ p "second" ])
                    """\list[num]{Header}{\item{first}\item{\b{second}}}"""

            it "nested environments" do
                rendersAs nestedListEnvironment
                    (D.List D.Dash D.Empty [ seq [ p "first ", D.List D.Asterisk D.Empty [ p "nested" ] ], p "second" ])
                    """\list{\item{first \list[asterisk]{\item{nested}}}\item{second}}"""

            it "definitions list" do
                rendersAs definitionsEnvironment
                    (D.DefList [ D.TAndD $ D.Term (p "a") /\ D.Definition (p "first"), D.TAndD $ D.Term (p "b") /\ D.Definition (p "second") ])
                    """\dl{\dt{a}{first}\dt{b}{second}}"""

            it "list with something besides the items is kept as it is" do
                rendersAs """\begin{list}\item{a} b\end{list}"""
                    (D.Custom "list" [] $ seq [ D.Custom "item" [] $ p "a", p " b" ])
                    """\list{\item{a} b}"""

            it "any command can be an environment" do
                rendersAs """\begin{b}bold\end{b} \begin{link}{https://x.y}site\end{link}"""
                    (seq [ D.Format D.Bold $ p "bold", p " ", D.Format (D.Link $ D.Url "https://x.y") $ p "site" ])
                    """\b{bold} \link{https://x.y}{site}"""

            it "unclosed environment is the unknown command" do
                """\begin{list}\item{a}""" `parsesTo` seq [ D.Custom "begin" [] $ p "list", D.Custom "item" [] $ p "a" ]

        describe "unknown commands" do

            it "names can have digits and dashes" do
                """\task-id{42}\x2{a}""" `roundTrips` seq [ D.Custom "task-id" [] $ p "42", D.Custom "x2" [] $ p "a" ]

            it "are kept" do
                """\foo{} \bar[opt]{x}{\b{y}} \b[opt]{z}""" `roundTrips`
                    seq
                        [ D.Custom "foo" [] D.Empty, p " "
                        , D.Custom "bar" [ "option" /\ "opt", "arg1" /\ "x" ] (D.Format D.Bold $ p "y"), p " "
                        , D.Custom "b" [ "option" /\ "opt" ] (p "z")
                        ]

            it "known commands with unexpected arguments are kept" do
                """\b{x}{y} \link{url}""" `roundTrips`
                    seq [ D.Custom "b" [ "arg1" /\ "x" ] (p "y"), p " ", D.Custom "link" [] (p "url") ]

        describe "extensions" do

            it "commands are converted from and to the tags" do
                let tag = M.parse' $ RepMarkup """see \task-id{42} and \b{\task-id[done]{7}}"""
                (M.collectCommands tag :: Array TaskId) `shouldEqual` [ TaskId { id : "42", done : false }, TaskId { id : "7", done : true } ]
                M.render (M.commandToTag $ TaskId { id : "1", done : true }) `shouldEqual` RepMarkup """\task-id[done]{1}"""

            it "commands with wrong arguments are not converted" do
                (M.collectCommands (M.parse' $ RepMarkup """\task-id{1}{2} \task-id[x]{3}""") :: Array TaskId) `shouldEqual` []

            it "commands are expanded" do
                M.expandCommands (\(TaskId { id }) -> D.Format (D.Link $ D.Url $ "https://tasks/" <> id) $ p $ "#" <> id)
                    (M.parse' $ RepMarkup """see \b{\task-id{42}}""")
                    `shouldEqual` seq [ p "see ", D.Format D.Bold $ D.Format (D.Link $ D.Url "https://tasks/42") $ p "#42" ]

        describe "plain text" do

            it "strips the formatting" do
                M.toPlainText (RepMarkup """\b{Zelda: \i{Tears}} of the\n\link{https://x.y}{Kingdom}""")
                    `shouldEqual` "Zelda: Tears of the\nKingdom"

            it "blocks are lines" do
                M.toPlainText (RepMarkup listWithWhitespace) `shouldEqual` "Header\nfirst\nsecond nested"
                M.toPlainText (RepMarkup tableWithWhitespace) `shouldEqual` "Name | Year\nDoom | 1993\nQuake | 1996"

            it "timestamps" do
                M.toPlainText (RepMarkup """\scheduled[+1w]{2024-05-01 10:30}{2024-05-02}""")
                    `shouldEqual` "scheduled 2024-05-01 10:30 – 2024-05-02 (+1w)"

            it "keeps unknown commands as they are" do
                M.toPlainText (RepMarkup """a \foo{b} c""") `shouldEqual` """a \foo{b} c"""

            it "broken markup is the text itself" do
                M.toPlainText (RepMarkup """a \b{b""") `shouldEqual` """a \b{b"""

            it "from plain text and back" do
                let str = "a \\b{c} {d} \\n\nnext"
                M.fromPlainText str `shouldEqual` RepMarkup """a \\b\{c\} \{d\} \\n\nnext"""
                M.toPlainText (M.fromPlainText str) `shouldEqual` str

        describe "to other formats" do

            it "`org`" do
                O.perform O.org { break : Doc.All, indent : Doc.Spaces 2 }
                    (M.parse' $ RepMarkup """\b{Doom} \scheduled[+1w]{2024-05-01 10:30}""")
                    `shouldEqual` "*Doom* SCHEDULED: <2024-05-01 Wed 10:30 +1w>"

            it "markdown" do
                O.perform O.markdown { break : Doc.All, indent : Doc.Spaces 2 }
                    (M.parse' $ RepMarkup """\i{Doom}: \link{https://doom.com}{site}""")
                    `shouldEqual` "*Doom*: [site](https://doom.com)"
