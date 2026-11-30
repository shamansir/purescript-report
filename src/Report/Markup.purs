module Report.Markup
  ( RepMarkup(..)
  , Markup(..)
  , Format(..)
  , parse
  , parse'
  , render
  , toPlainText
  , plainText
  , fromPlainText
  , escape
  , normalize
  ) where

-- | The rich text markup for the `.rep` format, inspired by LaTeX: only `\`, `{` and `}` are special.
-- |
-- | ```
-- | \b{bold} \i{italic} \u{underline} \s{strikethrough} \mono{monospaced} \hl{highlighted}
-- | \sub{subscript} \sup{superscript} \link{url}{text} \fg{color}{text} \bg{color}{text}
-- | \code{text} \code[language]{text}
-- | \\ \{ \}  -- escapes
-- | ```
-- |
-- | Some LaTeX names are accepted as aliases (`\textbf`, `\emph`, `\texttt`, `\href`, ...) and are rendered back using the short ones.
-- | Unknown commands (or known ones with unexpected arguments) are kept as `Command` and rendered back as they were.
-- | A backslash not followed by a letter or an escaped character, as well as an extra `}`, is just a text.

import Prelude

import Control.Alt ((<|>))
import Control.Lazy (defer)
import Control.Plus (empty)
import Data.Array as Array
import Data.Either (Either, either)
import Data.Foldable (foldMap, lookup)
import Data.Generic.Rep (class Generic)
import Data.List (toUnfoldable) as List
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (class Newtype)
import Data.Show.Generic (genericShow)
import Data.String (Pattern(..), Replacement(..), replaceAll) as String
import Data.String.CodeUnits (singleton) as CU
import Data.Tuple.Nested ((/\), type (/\))

import StringParser (Parser, ParseError, runParser)
import StringParser (char, oneOf, regex, eof, try, many, optionMaybe) as SP


-- | The raw markup source, a plain text is the valid markup as long as it has no `\`, `{` or `}` in it
newtype RepMarkup = RepMarkup String

derive instance Newtype RepMarkup _
derive newtype instance Eq RepMarkup
derive newtype instance Ord RepMarkup
instance Show RepMarkup where
  show (RepMarkup src) = "(RepMarkup " <> show src <> ")"


data Format
  = Bold
  | Italic
  | Underline
  | Strike
  | Mono
  | Highlight
  | Sub
  | Sup
  | Link String
  | Fg String
  | Bg String
  | Code (Maybe String)

derive instance Eq Format
derive instance Generic Format _
instance Show Format where show = genericShow


data Markup
  = Text String
  | Format Format (Array Markup)
  | Group (Array Markup) -- `{...}` without a command
  | Command String (Maybe String) (Array (Array Markup)) -- unknown command: name, `[option]`, `{arguments}`

derive instance Eq Markup
derive instance Generic Markup _
instance Show Markup where show x = genericShow x


parse :: RepMarkup -> Either ParseError (Array Markup)
parse (RepMarkup src) = runParser (markupP false <* SP.eof) src


-- | Never fails: when the markup is broken, the whole source is the text
parse' :: RepMarkup -> Array Markup
parse' markup@(RepMarkup src) = either (const [ Text src ]) identity $ parse markup


render :: Array Markup -> RepMarkup
render = RepMarkup <<< foldMap renderOne


toPlainText :: RepMarkup -> String
toPlainText = plainText <<< parse'


plainText :: Array Markup -> String
plainText markup = foldMap plainOne markup


fromPlainText :: String -> RepMarkup
fromPlainText = RepMarkup <<< escape


escape :: String -> String
escape =
  String.replaceAll (String.Pattern "\\") (String.Replacement "\\\\")
    >>> String.replaceAll (String.Pattern "{") (String.Replacement "\\{")
    >>> String.replaceAll (String.Pattern "}") (String.Replacement "\\}")


-- | Merge the adjacent texts and drop the empty ones
normalize :: Array Markup -> Array Markup
normalize = Array.foldl add []
  where
    add acc (Text "") = acc
    add acc (Text str) =
      case Array.unsnoc acc of
        Just { init, last : Text prev } -> Array.snoc init $ Text $ prev <> str
        _ -> Array.snoc acc $ Text str
    add acc (Format f inner) = Array.snoc acc $ Format f $ normalize inner
    add acc (Group inner) = Array.snoc acc $ Group $ normalize inner
    add acc (Command name opt args) = Array.snoc acc $ Command name opt $ normalize <$> args


{- Commands -}


-- | The name of the command, its `[option]` and its `{arguments}`
type RawCommand = { name :: String, option :: Maybe String, args :: Array (Array Markup) }


simpleFormats :: Array (Array String /\ Format)
simpleFormats =
  [ [ "b", "textbf" ] /\ Bold
  , [ "i", "textit", "emph" ] /\ Italic
  , [ "u", "underline" ] /\ Underline
  , [ "s", "sout" ] /\ Strike
  , [ "mono", "texttt" ] /\ Mono
  , [ "hl" ] /\ Highlight
  , [ "sub", "textsubscript" ] /\ Sub
  , [ "sup", "textsuperscript" ] /\ Sup
  ]


resolve :: RawCommand -> Markup
resolve cmd@{ name, option, args } =
  case option, args of
    Nothing, [ inner ] | Just format <- lookup name simpleFormats' -> Format format inner
    Nothing, [ url, inner ] | name == "link" || name == "href" -> Format (Link $ plainText url) inner
    Nothing, [ color, inner ] | name == "fg" || name == "textcolor" -> Format (Fg $ plainText color) inner
    Nothing, [ color, inner ] | name == "bg" || name == "colorbox" -> Format (Bg $ plainText color) inner
    lang, [ inner ] | name == "code" -> Format (Code lang) inner
    _, _ -> Command cmd.name cmd.option cmd.args
  where
    simpleFormats' = Array.concatMap (\(names /\ format) -> (_ /\ format) <$> names) simpleFormats


unresolve :: Format -> Array Markup -> RawCommand
unresolve format inner =
  case format of
    Bold -> simple "b"
    Italic -> simple "i"
    Underline -> simple "u"
    Strike -> simple "s"
    Mono -> simple "mono"
    Highlight -> simple "hl"
    Sub -> simple "sub"
    Sup -> simple "sup"
    Link url -> withArg "link" url
    Fg color -> withArg "fg" color
    Bg color -> withArg "bg" color
    Code lang -> { name : "code", option : lang, args : [ inner ] }
  where
    simple name = { name, option : Nothing, args : [ inner ] }
    withArg name arg = { name, option : Nothing, args : [ [ Text arg ], inner ] }


{- Rendering -}


renderOne :: Markup -> String
renderOne = case _ of
  Text str -> escape str
  Format format inner -> renderCommand $ unresolve format inner
  Group inner -> renderGroup inner
  Command name option args -> renderCommand { name, option, args }
  where
    renderGroup inner = "{" <> foldMap renderOne inner <> "}"
    renderCommand { name, option, args } =
      "\\" <> name <> maybe "" (\opt -> "[" <> opt <> "]") option <> foldMap renderGroup args


plainOne :: Markup -> String
plainOne = case _ of
  Text str -> str
  Format _ inner -> plainText inner
  Group inner -> plainText inner
  cmd@(Command _ _ _) -> renderOne cmd


{- Parsing -}


-- | When `nested`, stops before the closing `}`; otherwise treats the extra `}` as a text
markupP :: Boolean -> Parser (Array Markup)
markupP nested =
  normalize <<< List.toUnfoldable <$> SP.many (itemP nested)


itemP :: Boolean -> Parser Markup
itemP nested =
  escapedP
    <|> commandP
    <|> (Group <$> groupP)
    <|> textP
    <|> backslashP
    <|> (if nested then empty else Text "}" <$ SP.char '}')
  where
    escapedP = SP.try $ Text <<< CU.singleton <$> (SP.char '\\' *> SP.oneOf [ '\\', '{', '}' ])
    textP = Text <$> SP.regex "[^\\\\{}]+"
    backslashP = Text "\\" <$ SP.char '\\'


commandP :: Parser Markup
commandP = SP.try do
  _ <- SP.char '\\'
  name <- SP.regex "[a-zA-Z]+"
  option <- SP.optionMaybe $ SP.try $ SP.char '[' *> SP.regex "[^\\]{}\\\\]*" <* SP.char ']'
  args <- List.toUnfoldable <$> SP.many groupP
  pure $ resolve { name, option, args }


groupP :: Parser (Array Markup)
groupP = defer \_ -> SP.char '{' *> markupP true <* SP.char '}'
