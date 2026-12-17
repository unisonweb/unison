{-# LANGUAGE ApplicativeDo #-}
-- | Parser for a deliberately strict HTML fragment subset.
--
-- This parser is independent of Unison. It uses the injected code parser for
-- interpolation holes, in the same way `Unison.Syntax.Parser.Doc` receives
-- parsers for identifiers and embedded code. The parser rejects browser-style
-- error recovery (for example, implicit closing tags) rather than guessing a
-- conforming DOM repair. It is HTML5-flavored: void elements, raw-text
-- elements, lowercase-canonicalized names, and HTML entities are supported.
module Unison.Syntax.Parser.Html
  ( fragment,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard, void)
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char (char, space1)
import Text.Megaparsec.Char.Lexer qualified as LP
import Unison.Syntax.Lexer (lit)
import Unison.Syntax.Parser.Html.Data
import Prelude hiding (take, zipWith)

-- | Parse an HTML fragment. The 'end' parser is evaluated at node boundaries
-- to decide whether the fragment is finished. The embedded-code parser takes
-- a termination parser and returns whatever representation the host language
-- uses for a parsed hole.
fragment ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m () ->
  m (Fragment code)
fragment code end =
  Fragment <$> (nodes code end False False <* end)

spaces :: (Ord e, P.MonadParsec e String m) => m ()
spaces = LP.space space1 (LP.skipLineComment "--") (LP.skipBlockCommentNested "{-" "-}")

nodes ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m () ->
  Bool ->
  Bool ->
  m [Node code]
nodes code end preserve inForeignContent =
  P.many (P.try (P.notFollowedBy end *> node code end preserve inForeignContent))

node ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m () ->
  Bool ->
  Bool ->
  m (Node code)
node code end preserve inForeignContent =
  P.label "HTML node" $
    element code end preserve inForeignContent
      <|> P.try comment
      <|> P.try (hole code)
      <|> P.try (text preserve end)

element ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m () ->
  Bool ->
  Bool ->
  m (Node code)
element code end preserve inForeignContent =
  P.label "HTML element" $ P.try do
    StartTag tagName tagAttributes tagInForeignContent tagStartChildren <- startTag inForeignContent code
    let elementForeign = tagInForeignContent || tagName `elem` ["svg", "math"]
        preserveChildren = preserve || tagName `elem` ["pre", "textarea"]
    children <-
      case tagStartChildren of
        VoidElement -> pure []
        SelfClosing -> pure []
        Normal ->
          nodes code end preserveChildren elementForeign
        RawText -> do
          raw <- rawText tagName tagInForeignContent
          pure [Text raw]
    let needsClose = case tagStartChildren of
          Normal -> True
          RawText -> False
          _ -> False
    if needsClose
      then closingTag tagName elementForeign
      else pure ()
    pure $ Element tagName tagAttributes children

data StartTag code = StartTag String [Attribute code] Bool StartKind

data StartKind = Normal | VoidElement | SelfClosing | RawText
  deriving (Eq)

startTag ::
  (Ord e, P.MonadParsec e String m) =>
  Bool ->
  (m () -> m code) ->
  m (StartTag code)
startTag inForeignContent code =
  P.label "HTML start tag" do
    voidP (lit "<")
    name <- rawName inForeignContent <* spaces
    attrs <- P.many (attribute inForeignContent code)
    spaces
    selfClosing <- P.option False (True <$ P.try (lit "/"))
    voidP (lit ">")
    guard (not (selfClosing && name `notElem` voidElements && not inForeignContent))
    let startChildren
          | name `elem` voidElements = VoidElement
          | selfClosing = SelfClosing
          | rawTextOnly name = RawText
          | otherwise = Normal
    pure (StartTag name attrs inForeignContent startChildren)

attribute ::
  (Ord e, P.MonadParsec e String m) =>
  Bool ->
  (m () -> m code) ->
  m (Attribute code)
attribute inForeignContent code = P.try $ do
  name <- rawName inForeignContent
  spaces
  values <-
    P.optional do
      voidP (lit "=")
      spaces
      quotedAttributeValue code
  pure $ Attribute name (fromMaybe [AttributeText ""] values)

quotedAttributeValue ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m [AttributePart code]
quotedAttributeValue code = do
  quote <- P.satisfy (`elem` ("\"'" :: String))
  let attributePart =
        P.try (AttributeEmbed <$> holeWithCode code)
          <|> P.try (AttributeText <$> textChunk (== quote))
  P.manyTill attributePart (char quote)

textChunk ::
  (Ord e, P.MonadParsec e String m) =>
  (Char -> Bool) ->
  m String
textChunk isExcluded = do
  xs <- P.manyTill (P.satisfy (not . isExcluded)) (P.lookAhead (P.satisfy isExcluded))
  pure $ decodeEntityText xs

hole ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m (Node code)
hole code = Embed <$> holeWithCode code

holeWithCode ::
  (Ord e, P.MonadParsec e String m) =>
  (m () -> m code) ->
  m code
holeWithCode code = do
  voidP (lit "{{")
  code (P.lookAhead (voidP $ lit "}}"))
    <* voidP (lit "}}")

comment ::
  (Ord e, P.MonadParsec e String m) => m (Node code)
comment = P.label "HTML comment" do
  voidP (lit "<!--")
  xs <- P.manyTill P.anySingle (P.lookAhead (lit "-->"))
  voidP (lit "-->")
  pure $ Comment (collapseWhitespace xs)

text ::
  (Ord e, P.MonadParsec e String m) =>
  Bool ->
  m () ->
  m (Node code)
text preserve end =
  P.label "HTML text" do
    xs <-
      P.many
        (P.try (P.notFollowedBy end *> P.notFollowedBy (P.lookAhead (char '<')) *> textChar))
    let textValue = concat xs
        normalized = if preserve then textValue else collapseWhitespace textValue
    guard (not (null normalized))
    pure (Text normalized)
  where
    textChar =
      P.try entity
        <|> P.try (lit "\\{{" *> pure "{{")
        <|> (P.satisfy (\c -> c /= '<' && c /= '&' && c /= '{') >>= pure . (: []))

rawText ::
  (Ord e, P.MonadParsec e String m) =>
  String ->
  Bool ->
  m String
rawText tagName inForeignContent = do
  xs <- P.manyTill P.anySingle (P.lookAhead (closingTag tagName inForeignContent))
  closingTag tagName inForeignContent
  pure $ decodeEntityText xs

closingTag ::
  (Ord e, P.MonadParsec e String m) =>
  String ->
  Bool ->
  m ()
closingTag expected inForeignContent = P.label "HTML closing tag" do
  actual <-
    P.try $ do
      voidP (lit "</")
      actual <- rawName inForeignContent
      spaces
      voidP (lit ">")
      pure actual
  guard (actual == expected || caseInsensitiveEqual actual expected)

rawName ::
  (Ord e, P.MonadParsec e String m) =>
  Bool ->
  m String
rawName inForeignContent = P.label "HTML or attribute name" do
  first <- P.satisfy isAlpha
  rest <- P.many (P.satisfy (\c -> isAlphaNum c || c `elem` ("-_:.:" :: String)))
  let name = first : rest
  pure (if inForeignContent then name else map toLower name)

entity ::
  (Ord e, P.MonadParsec e String m) => m String
entity = P.try do
  voidP (lit "&")
  value <-
    (P.try decimal <|> P.try hexadecimal <|> named)
      <* voidP (lit ";")
  pure value
  where
    decimal = chr <$> (lit "#" *> LP.decimal)
    hexadecimal = chr <$> ((lit "#x" <|> lit "#X") *> LP.hexadecimal)
    chr = pure . toEnum

named ::
  (Ord e, P.MonadParsec e String m) => m String
named = P.label "HTML entity" $ P.try do
  name <- P.takeWhile1P (Just "entity name") isAlphaNum
  case List.lookup name entities of
    Just value -> pure value
    Nothing -> P.empty

-- | Decode HTML character references in a raw text/attribute string. Invalid
-- references are left unchanged here only because this helper cannot report
-- errors; `entity` is the error-reporting parser used in parsed text.
decodeEntityText :: String -> String
decodeEntityText input = go input
  where
    go ('&' : rest) =
      let (name, afterName) = span (\c -> isAlphaNum c || c == '#') rest
       in if null afterName || head afterName /= ';'
            then '&' : go rest
            else case lookup name entities of
              Just value -> value <> go (tail afterName)
              Nothing -> '&' : go rest
    go (c : cs) = c : go cs
    go [] = []

caseInsensitiveEqual :: String -> String -> Bool
caseInsensitiveEqual a b = map toLower a == map toLower b

collapseWhitespace :: String -> String
collapseWhitespace = foldr go []
  where
    go c acc
      | isSpace c = ' ' : dropWhile isSpace acc
      | otherwise = c : acc

voidP :: (Ord e, P.MonadParsec e String m) => m a -> m ()
voidP = void

voidElements :: [String]
voidElements =
  [ "area", "base", "br", "col", "embed", "hr",
    "img", "input", "link", "meta", "param", "source", "track", "wbr"
  ]

rawTextOnly :: String -> Bool
rawTextOnly name = name `elem` ["script", "style", "textarea", "title"]

entities :: [(String, String)]
entities =
  [ ("amp", "&"),
    ("lt", "<"),
    ("gt", ">"),
    ("quot", "\""),
    ("apos", "'"),
    ("nbsp", "\xa0"),
    ("mdash", "—"),
    ("ndash", "–"),
    ("hellip", "…"),
    ("copy", "©"),
    ("reg", "®"),
    ("trade", "™"),
    ("laquo", "«"),
    ("raquo", "»"),
    ("times", "×"),
    ("divide", "÷"),
    ("plusmn", "±"),
    ("deg", "°"),
    ("micro", "µ"),
    ("para", "¶"),
    ("middot", "·"),
    ("bull", "•"),
    ("dagger", "†"),
    ("Dagger", "‡"),
    ("larr", "←"),
    ("rarr", "→"),
    ("uarr", "↑"),
    ("darr", "↓"),
    ("harr", "↔")
  ]
