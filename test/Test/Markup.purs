module Test.Markup where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect.Aff (Aff)

import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

import StringParser (printParserError)

import Report.Markup (RepMarkup(..), Markup(..), Format(..))
import Report.Markup (parse, render, toPlainText, fromPlainText) as M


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


spec :: Spec Unit
spec =
    describe "`.rep` markup" do

        describe "parsing and rendering" do

            it "plain text" do
                "Batman & Robin #1: 50% off / 1/2 *not bold*" `roundTrips` [ Text "Batman & Robin #1: 50% off / 1/2 *not bold*" ]

            it "empty" do
                "" `roundTrips` []

            it "multiline text" do
                "first line\nsecond line" `roundTrips` [ Text "first line\nsecond line" ]

            it "simple formats" do
                "\\b{bold} \\i{italic} \\u{under} \\s{strike} \\mono{mono} \\hl{high} H\\sub{2}O x\\sup{2}" `roundTrips`
                    [ Format Bold [ Text "bold" ], Text " "
                    , Format Italic [ Text "italic" ], Text " "
                    , Format Underline [ Text "under" ], Text " "
                    , Format Strike [ Text "strike" ], Text " "
                    , Format Mono [ Text "mono" ], Text " "
                    , Format Highlight [ Text "high" ], Text " H"
                    , Format Sub [ Text "2" ], Text "O x"
                    , Format Sup [ Text "2" ]
                    ]

            it "nested formats" do
                "\\b{Zelda: \\i{Tears} of the Kingdom}" `roundTrips`
                    [ Format Bold [ Text "Zelda: ", Format Italic [ Text "Tears" ], Text " of the Kingdom" ] ]

            it "formats spanning lines" do
                "\\b{first\nsecond}" `roundTrips` [ Format Bold [ Text "first\nsecond" ] ]

            it "empty format" do
                "\\b{}" `roundTrips` [ Format Bold [] ]

            it "link" do
                "see \\link{https://example.com/a?b=c}{\\b{the} site}" `roundTrips`
                    [ Text "see ", Format (Link "https://example.com/a?b=c") [ Format Bold [ Text "the" ], Text " site" ] ]

            it "colors" do
                "\\fg{red}{alert} \\bg{#ffcc00}{marked}" `roundTrips`
                    [ Format (Fg "red") [ Text "alert" ], Text " ", Format (Bg "#ffcc00") [ Text "marked" ] ]

            it "code with and without the language" do
                "\\code{x + 1} \\code[purescript]{map f xs}" `roundTrips`
                    [ Format (Code Nothing) [ Text "x + 1" ], Text " ", Format (Code $ Just "purescript") [ Text "map f xs" ] ]

            it "escapes" do
                "a \\\\ b \\{c\\}" `roundTrips` [ Text "a \\ b {c}" ]

            it "group without a command" do
                "a {b \\i{c}} d" `roundTrips` [ Text "a ", Group [ Text "b ", Format Italic [ Text "c" ] ], Text " d" ]

            it "unknown commands are kept" do
                "\\foo \\bar[opt]{x}{\\b{y}} \\b[opt]{z}" `roundTrips`
                    [ Command "foo" Nothing [], Text " "
                    , Command "bar" (Just "opt") [ [ Text "x" ], [ Format Bold [ Text "y" ] ] ], Text " "
                    , Command "b" (Just "opt") [ [ Text "z" ] ]
                    ]

            it "known commands with unexpected arguments are kept" do
                "\\b{x}{y} \\link{url}" `roundTrips`
                    [ Command "b" Nothing [ [ Text "x" ], [ Text "y" ] ], Text " "
                    , Command "link" Nothing [ [ Text "url" ] ]
                    ]

            it "lone backslash is a text" do
                "C:\\ 1\\2 end\\" `parsesTo` [ Text "C:\\ 1\\2 end\\" ]

            it "extra closing brace is a text" do
                "a } b" `parsesTo` [ Text "a } b" ]

            it "LaTeX aliases are rendered with the short names" do
                "\\textbf{a}\\emph{b}\\texttt{c}\\href{u}{d}" `parsesTo`
                    [ Format Bold [ Text "a" ], Format Italic [ Text "b" ], Format Mono [ Text "c" ], Format (Link "u") [ Text "d" ] ]
                M.render [ Format Bold [ Text "a" ], Format Italic [ Text "b" ], Format Mono [ Text "c" ], Format (Link "u") [ Text "d" ] ]
                    `shouldEqual` RepMarkup "\\b{a}\\i{b}\\mono{c}\\link{u}{d}"

            it "special characters in the arguments are escaped" do
                M.render [ Format (Link "a}b") [ Text "{x}" ] ] `shouldEqual` RepMarkup "\\link{a\\}b}{\\{x\\}}"
                "\\link{a\\}b}{\\{x\\}}" `parsesTo` [ Format (Link "a}b") [ Text "{x}" ] ]

            it "unclosed brace fails" do
                case M.parse $ RepMarkup "\\b{never closed" of
                    Left _ -> pure unit
                    Right markup -> fail $ "Expected to fail, got: " <> show markup

        describe "plain text" do

            it "strips the formatting" do
                M.toPlainText (RepMarkup "\\b{Zelda: \\i{Tears}} of the \\link{https://x.y}{Kingdom}") `shouldEqual` "Zelda: Tears of the Kingdom"

            it "keeps unknown commands as they are" do
                M.toPlainText (RepMarkup "a \\foo{b} c") `shouldEqual` "a \\foo{b} c"

            it "broken markup is the text itself" do
                M.toPlainText (RepMarkup "a \\b{b") `shouldEqual` "a \\b{b"

            it "from plain text and back" do
                let str = "a \\b{c} {d}"
                M.fromPlainText str `shouldEqual` RepMarkup "a \\\\b\\{c\\} \\{d\\}"
                M.toPlainText (M.fromPlainText str) `shouldEqual` str
