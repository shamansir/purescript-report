module Test.Markup where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple.Nested ((/\))
import Effect.Aff (Aff)

import Color (rgb) as Color

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

import StringParser (printParserError)

import Data.Text.Format (Tag(..), Format(..), Url(..), ProgrammingLanguage(..)) as D

import Report.Core (Url(..), ProgrammingLanguage(..))
import Report.Markup (RepMarkup(..), Markup(..), Format(..))
import Report.Markup (parse, parse', render, toPlainText, fromPlainText, toTag) as M


parsesTo :: String -> Array Markup -> Aff Unit
parsesTo src expected =
    case M.parse $ RepMarkup src of
        Left err -> fail $ "Failed to parse `" <> src <> "`: " <> printParserError err
        Right markup -> markup `shouldEqual` expected


-- | parses to the expected markup and renders back to the same source
roundTrips :: String -> Array Markup -> Aff Unit
roundTrips src expected = do
    src `parsesTo` expected
    unwrap (M.render expected) `shouldEqual` src


-- | `Tag` has no `Eq` instance
tagOf :: String -> D.Tag -> Aff Unit
tagOf src expected = show (M.toTag $ M.parse' $ RepMarkup src) `shouldEqual` show expected


command :: String -> Maybe String -> Array Markup -> Array (Array Markup) -> Markup
command name option first rest = Command name option $ NEA.cons' first rest


twoLines :: String
twoLines = """first line
second line"""


boldSpanningLines :: String
boldSpanningLines = """\b{first
second\nthird}"""


withLineBreaks :: String
withLineBreaks = """a\nb
c"""


spec :: Spec Unit
spec =
    describe "`.rep` markup" do

        describe "parsing and rendering" do

            it "plain text" do
                """Batman & Robin #1: 50% off / 1/2 *not bold*""" `roundTrips` [ Plain "Batman & Robin #1: 50% off / 1/2 *not bold*" ]

            it "empty" do
                "" `roundTrips` []

            it "multiline text" do
                twoLines `roundTrips` [ Plain "first line\nsecond line" ]

            it "explicit line break" do
                """first\nsecond \nabla""" `roundTrips` [ Plain "first", LineBreak, Plain "second ", LineBreak, Plain "abla" ]

            it "`\\n` with the braces is still a line break" do
                """a\n{b}""" `roundTrips` [ Plain "a", LineBreak, Group [ Plain "b" ] ]

            it "simple formats" do
                """\b{bold} \i{italic} \u{under} \s{strike} \mono{mono} \hl{high} H\sub{2}O x\sup{2}""" `roundTrips`
                    [ Format Bold [ Plain "bold" ], Plain " "
                    , Format Italic [ Plain "italic" ], Plain " "
                    , Format Underline [ Plain "under" ], Plain " "
                    , Format Strike [ Plain "strike" ], Plain " "
                    , Format Mono [ Plain "mono" ], Plain " "
                    , Format Highlight [ Plain "high" ], Plain " H"
                    , Format Sub [ Plain "2" ], Plain "O x"
                    , Format Sup [ Plain "2" ]
                    ]

            it "nested formats" do
                """\b{Zelda: \i{Tears} of the Kingdom}""" `roundTrips`
                    [ Format Bold [ Plain "Zelda: ", Format Italic [ Plain "Tears" ], Plain " of the Kingdom" ] ]

            it "formats spanning lines" do
                boldSpanningLines `roundTrips` [ Format Bold [ Plain "first\nsecond", LineBreak, Plain "third" ] ]

            it "empty format" do
                """\b{}""" `roundTrips` [ Format Bold [] ]

            it "link" do
                """see \link{https://example.com/a?b=c}{\b{the} site}""" `roundTrips`
                    [ Plain "see ", Format (Link $ Url "https://example.com/a?b=c") [ Format Bold [ Plain "the" ], Plain " site" ] ]

            it "colors" do
                """\fg{red}{alert} \bg{#ffcc00}{marked}""" `roundTrips`
                    [ Format (Fg "red") [ Plain "alert" ], Plain " ", Format (Bg "#ffcc00") [ Plain "marked" ] ]

            it "code with and without the language" do
                """\code{x + 1} \code[purescript]{map f xs}""" `roundTrips`
                    [ Format (Code Nothing) [ Plain "x + 1" ], Plain " "
                    , Format (Code $ Just $ ProgrammingLanguage "purescript") [ Plain "map f xs" ]
                    ]

            it "escapes" do
                """a \\ b \{c\} \\n""" `roundTrips` [ Plain "a \\ b {c} \\n" ]

            it "group without a command" do
                """a {b \i{c}} d""" `roundTrips` [ Plain "a ", Group [ Plain "b ", Format Italic [ Plain "c" ] ], Plain " d" ]

            it "commands without the braces are a text" do
                """\foo bar \b \i[x] \foo""" `parsesTo` [ Plain """\foo bar \b \i[x] \foo""" ]

            it "unknown commands are kept" do
                """\foo{} \bar[opt]{x}{\b{y}} \b[opt]{z}""" `roundTrips`
                    [ command "foo" Nothing [] [], Plain " "
                    , command "bar" (Just "opt") [ Plain "x" ] [ [ Format Bold [ Plain "y" ] ] ], Plain " "
                    , command "b" (Just "opt") [ Plain "z" ] []
                    ]

            it "known commands with unexpected arguments are kept" do
                """\b{x}{y} \link{url}""" `roundTrips`
                    [ command "b" Nothing [ Plain "x" ] [ [ Plain "y" ] ], Plain " "
                    , command "link" Nothing [ Plain "url" ] []
                    ]

            it "lone backslash is a text" do
                """C:\ 1\2 end\""" `parsesTo` [ Plain """C:\ 1\2 end\""" ]

            it "extra closing brace is a text" do
                """a } b""" `parsesTo` [ Plain "a } b" ]

            it "LaTeX aliases are rendered with the short names" do
                let expected = [ Format Bold [ Plain "a" ], Format Italic [ Plain "b" ], Format Mono [ Plain "c" ], Format (Link $ Url "u") [ Plain "d" ] ]
                """\textbf{a}\emph{b}\texttt{c}\href{u}{d}""" `parsesTo` expected
                M.render expected `shouldEqual` RepMarkup """\b{a}\i{b}\mono{c}\link{u}{d}"""

            it "special characters in the arguments are escaped" do
                """\link{a\}b}{\{x\}}""" `roundTrips` [ Format (Link $ Url "a}b") [ Plain "{x}" ] ]

            it "unclosed brace fails" do
                case M.parse $ RepMarkup """\b{never closed""" of
                    Left _ -> pure unit
                    Right markup -> fail $ "Expected to fail, got: " <> show markup

        describe "plain text" do

            it "strips the formatting" do
                M.toPlainText (RepMarkup """\b{Zelda: \i{Tears}} of the\n\link{https://x.y}{Kingdom}""")
                    `shouldEqual` "Zelda: Tears of the\nKingdom"

            it "keeps unknown commands as they are" do
                M.toPlainText (RepMarkup """a \foo{b} c""") `shouldEqual` """a \foo{b} c"""

            it "broken markup is the text itself" do
                M.toPlainText (RepMarkup """a \b{b""") `shouldEqual` """a \b{b"""

            it "from plain text and back" do
                let str = """a \b{c} {d} \n"""
                M.fromPlainText str `shouldEqual` RepMarkup """a \\b\{c\} \{d\} \\n"""
                M.toPlainText (M.fromPlainText str) `shouldEqual` str

        describe "to `purescript-doc`" do

            it "plain text" do
                """plain""" `tagOf` D.Plain "plain"

            it "empty" do
                "" `tagOf` D.Empty

            it "formats" do
                """\b{a \i{b}} \s{c}\mono{d}""" `tagOf`
                    D.Join D.Empty
                        [ D.Format D.Bold $ D.Join D.Empty [ D.Plain "a ", D.Format D.Emphasis $ D.Plain "b" ]
                        , D.Plain " "
                        , D.Format D.Strikethrough $ D.Plain "c"
                        , D.Format D.Monospaced $ D.Plain "d"
                        ]

            it "line breaks, both explicit and in the source" do
                withLineBreaks `tagOf` D.Join D.Empty [ D.Plain "a", D.Newline, D.Plain "b", D.Newline, D.Plain "c" ]

            it "link and code" do
                """\link{https://x.y}{site} \code{x} \code[purs]{y}""" `tagOf`
                    D.Join D.Empty
                        [ D.Format (D.Link $ D.Url "https://x.y") $ D.Plain "site"
                        , D.Plain " "
                        , D.Format (D.Code $ D.ProgrammingLanguage "") $ D.Plain "x"
                        , D.Plain " "
                        , D.Format (D.Code $ D.ProgrammingLanguage "purs") $ D.Plain "y"
                        ]

            it "colors: hex ones are parsed" do
                """\fg{red}{a}\bg{#ff0000}{b}""" `tagOf`
                    D.Join D.Empty
                        [ D.Format (D.Fg $ Left "red") $ D.Plain "a"
                        , D.Format (D.Bg $ Right $ Color.rgb 255 0 0) $ D.Plain "b"
                        ]

            it "group is flattened" do
                """{a}""" `tagOf` D.Plain "a"

            it "unknown command is `Custom`" do
                """\foo[opt]{\b{x}}{y}""" `tagOf`
                    D.Custom "foo" [ "option" /\ "opt", "arg1" /\ """\b{x}""" ] (D.Plain "y")
