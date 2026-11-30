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
  , toTag
  ) where

-- | The rich text markup for the `.rep` format, inspired by LaTeX: only `\`, `{` and `}` are special.
-- |
-- | ```
-- | \b{bold} \i{italic} \u{underline} \s{strikethrough} \mono{monospaced} \hl{highlighted}
-- | \sub{subscript} \sup{superscript} \link{url}{text} \fg{color}{text} \bg{color}{text}
-- | \code{text} \code[language]{text}
-- | \n        -- line break
-- | \\ \{ \}  -- escapes
-- | ```
-- |
-- | A command always has at least one `{argument}`, `\foo` without the braces is just a text.
-- | Some LaTeX names are accepted as aliases (`\textbf`, `\emph`, `\texttt`, `\href`, ...) and are rendered back using the short ones.
-- | Unknown commands (or known ones with unexpected arguments) are kept as `Command` and rendered back as they were.
-- | A backslash not followed by a command or an escaped character, as well as an extra `}`, is just a text.
-- | The newlines in the source are kept as they are, `\n` is the explicit line break.

import Prelude

import Control.Alt ((<|>))
import Control.Lazy (defer)
import Control.Plus (empty)
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either)
import Data.Foldable (foldMap, lookup)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Generic.Rep (class Generic)
import Data.List (toUnfoldable) as List
import Data.Maybe (Maybe(..), maybe, fromMaybe)
import Data.Newtype (class Newtype, unwrap)
import Data.Show.Generic (genericShow)
import Data.String (Pattern(..), Replacement(..), replaceAll, split) as String
import Data.String.CodeUnits (singleton) as CU
import Data.Tuple.Nested ((/\), type (/\))

import Color (fromHexString) as Color

import StringParser (Parser, ParseError, runParser)
import StringParser (char, oneOf, regex, eof, try, many, many1, optionMaybe) as SP

import Data.Text.Format (Tag(..), Format(..), Url(..), ProgrammingLanguage(..)) as D

import Report.Core (Url(..), ProgrammingLanguage(..))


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
  | Link Url
  | Fg String
  | Bg String
  | Code (Maybe ProgrammingLanguage)

derive instance Eq Format
derive instance Generic Format _
instance Show Format where show = genericShow


data Markup
  = Plain String
  | LineBreak
  | Format Format (Array Markup)
  | Group (Array Markup) -- `{...}` without a command
  | Command String (Maybe String) (NonEmptyArray (Array Markup)) -- unknown command: name, `[option]`, `{arguments}`

derive instance Eq Markup
derive instance Generic Markup _
instance Show Markup where show x = genericShow x


parse :: RepMarkup -> Either ParseError (Array Markup)
parse (RepMarkup src) = runParser (markupP false <* SP.eof) src


-- | Never fails: when the markup is broken, the whole source is the text
parse' :: RepMarkup -> Array Markup
parse' markup@(RepMarkup src) = either (const [ Plain src ]) identity $ parse markup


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
    add acc (Plain "") = acc
    add acc (Plain str) =
      case Array.unsnoc acc of
        Just { init, last : Plain prev } -> Array.snoc init $ Plain $ prev <> str
        _ -> Array.snoc acc $ Plain str
    add acc LineBreak = Array.snoc acc LineBreak
    add acc (Format f inner) = Array.snoc acc $ Format f $ normalize inner
    add acc (Group inner) = Array.snoc acc $ Group $ normalize inner
    add acc (Command name opt args) = Array.snoc acc $ Command name opt $ normalize <$> args


{- Commands -}


-- | The name of the command, its `[option]` and its `{arguments}`
type RawCommand = { name :: String, option :: Maybe String, args :: NonEmptyArray (Array Markup) }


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
resolve cmd@{ name, option } =
  case option, NEA.toArray cmd.args of
    Nothing, [ inner ] | Just format <- lookup name simpleFormats' -> Format format inner
    Nothing, [ url, inner ] | name == "link" || name == "href" -> Format (Link $ Url $ plainText url) inner
    Nothing, [ color, inner ] | name == "fg" || name == "textcolor" -> Format (Fg $ plainText color) inner
    Nothing, [ color, inner ] | name == "bg" || name == "colorbox" -> Format (Bg $ plainText color) inner
    lang, [ inner ] | name == "code" -> Format (Code $ ProgrammingLanguage <$> lang) inner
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
    Link (Url url) -> withArg "link" url
    Fg color -> withArg "fg" color
    Bg color -> withArg "bg" color
    Code lang -> { name : "code", option : unwrap <$> lang, args : NEA.singleton inner }
  where
    simple name = { name, option : Nothing, args : NEA.singleton inner }
    withArg name arg = { name, option : Nothing, args : NEA.cons' [ Plain arg ] [ inner ] }


{- Rendering -}


renderOne :: Markup -> String
renderOne = case _ of
  Plain str -> escape str
  LineBreak -> "\\n"
  Format format inner -> renderCommand $ unresolve format inner
  Group inner -> renderGroup inner
  Command name option args -> renderCommand { name, option, args }
  where
    renderGroup inner = "{" <> foldMap renderOne inner <> "}"
    renderCommand { name, option, args } =
      "\\" <> name <> maybe "" (\opt -> "[" <> opt <> "]") option <> foldMap renderGroup args


plainOne :: Markup -> String
plainOne = case _ of
  Plain str -> str
  LineBreak -> "\n"
  Format _ inner -> plainText inner
  Group inner -> plainText inner
  cmd@(Command _ _ _) -> renderOne cmd


{- Conversion to `purescript-doc` -}


-- | The newlines (both the explicit and the ones in the source) are `Newline`s,
-- | unknown commands are `Custom` with the last argument as the content and the other ones as `argN` attributes.
toTag :: Array Markup -> D.Tag
toTag markup = joinTags $ Array.concatMap toTags markup


-- | `Plain` with newlines and `Group` produce several tags, so that they are joined on the same level
toTags :: Markup -> Array D.Tag
toTags = case _ of
  Plain str ->
    Array.filter notEmpty
      $ Array.intersperse D.Newline
      $ D.Plain <$> String.split (String.Pattern "\n") str
  LineBreak -> [ D.Newline ]
  Format format inner -> [ D.Format (toDocFormat format) $ toTag inner ]
  Group inner -> Array.concatMap toTags inner
  Command name option args ->
    Array.singleton $ D.Custom name
      ( maybe [] (\opt -> [ "option" /\ opt ]) option
          <> mapWithIndex (\idx arg -> ("arg" <> show (idx + 1)) /\ unwrap (render arg)) (NEA.init args)
      )
      $ toTag $ NEA.last args
  where
    notEmpty (D.Plain "") = false
    notEmpty _ = true


toDocFormat :: Format -> D.Format
toDocFormat = case _ of
  Bold -> D.Bold
  Italic -> D.Emphasis
  Underline -> D.Underline
  Strike -> D.Strikethrough
  Mono -> D.Monospaced
  Highlight -> D.Highlight
  Sub -> D.Sub
  Sup -> D.Sup
  Link (Url url) -> D.Link $ D.Url url
  Fg color -> D.Fg $ toDocColor color
  Bg color -> D.Bg $ toDocColor color
  Code lang -> D.Code $ D.ProgrammingLanguage $ fromMaybe "" $ unwrap <$> lang
  where
    toDocColor color = maybe (Left color) Right $ Color.fromHexString color


joinTags :: Array D.Tag -> D.Tag
joinTags = case _ of
  [] -> D.Empty
  [ one ] -> one
  many -> D.Join D.Empty many


{- Parsing -}


-- | When `nested`, stops before the closing `}`; otherwise treats the extra `}` as a text
markupP :: Boolean -> Parser (Array Markup)
markupP nested =
  normalize <<< List.toUnfoldable <$> SP.many (itemP nested)


itemP :: Boolean -> Parser Markup
itemP nested =
  commandP
    <|> escapedP
    <|> (Group <$> groupP)
    <|> textP
    <|> backslashP
    <|> (if nested then empty else Plain "}" <$ SP.char '}')
  where
    escapedP = SP.try $ SP.char '\\' *> (lineBreakP <|> Plain <<< CU.singleton <$> SP.oneOf [ '\\', '{', '}' ])
    lineBreakP = LineBreak <$ SP.char 'n'
    textP = Plain <$> SP.regex "[^\\\\{}]+"
    backslashP = Plain "\\" <$ SP.char '\\'


-- | `\n` is never a command, so `\n{x}` is a line break followed by a group
commandP :: Parser Markup
commandP = SP.try do
  _ <- SP.char '\\'
  name <- SP.regex "[a-zA-Z]+"
  when (name == "n") $ empty
  option <- SP.optionMaybe $ SP.try $ SP.char '[' *> SP.regex "[^\\]{}\\\\]*" <* SP.char ']'
  args <- NEA.fromFoldable1 <$> SP.many1 groupP
  pure $ resolve { name, option, args }


groupP :: Parser (Array Markup)
groupP = defer \_ -> SP.char '{' *> markupP true <* SP.char '}'
