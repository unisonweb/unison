module Unison.Test.Html (test) where

import EasyTest
import Text.Megaparsec qualified as P
import Unison.Syntax.Parser.Html qualified as HP
import Unison.Syntax.Parser.Html.Data qualified as HTML

test :: Test ()
test =
  scope "HtmlParser" . tests $
    [ t "" (HTML.Fragment []),
      t "<div>hello</div>" (HTML.Fragment [element "div" [] [HTML.Text "hello"]]),
      t "<DIV CLASS=\"card\">hello</DIV>" (HTML.Fragment [element "div" [attribute "class" [textPart "card"]] [HTML.Text "hello"]]),
      t "<div class=\"card\">hello</div>" (HTML.Fragment [element "div" [attribute "class" [textPart "card"]] [HTML.Text "hello"]]),
      t "<div><br></div>" (HTML.Fragment [element "div" [] [element "br" [] []]]),
      t "<div><br/></div>" (HTML.Fragment [element "div" [] [element "br" [] []]]),
      t "<pre>  hello\n  world</pre>" (HTML.Fragment [element "pre" [] [HTML.Text "  hello\n  world"]]),
      t "hello\n   world" (HTML.Fragment [HTML.Text "hello world"]),
      t "<p>fish &amp; chips</p>" (HTML.Fragment [element "p" [] [HTML.Text "fish & chips"]]),
      t "<p>{{ \"chirp\" }}</p>" (HTML.Fragment [element "p" [] [HTML.Embed " \"chirp\" "]]),
      t "<p class=\"{{ cls }} bar\">text</p>" (HTML.Fragment [element "p" [attribute "class" [HTML.AttributeEmbed " cls ", textPart " bar"]] [HTML.Text "text"]]),
      t "<!-- hello -->" (HTML.Fragment [HTML.Comment " hello "]),
      t "<script>if (x < y) {}</script>" (HTML.Fragment [element "script" [] [HTML.Text "if (x < y) {}"]]),
      tError "<div><p>unclosed</div>",
      tError "<div/>",
      tError "hello</div>",
      tError "<div class=card>hello</div>"
    ]

t :: String -> HTML.Fragment String -> Test ()
t source expected =
  scope source $ case parse source of
    Left e -> crash (show e)
    Right actual ->
      if actual == expected
        then ok
        else do
          note $ "expected: " ++ show expected
          note $ "actual  : " ++ show actual
          crash "actual != expected"

tError :: String -> Test ()
tError source = scope source $ case parse source of
  Left _ -> ok
  Right actual -> do
    note $ "expected parse failure, got: " ++ show actual
    crash "expected parse failure"

parse :: String -> Either (P.ParseErrorBundle String String) (HTML.Fragment String)
parse source =
  P.runParser (HP.fragment (\end -> P.manyTill P.anySingle end) P.eof) "test case" source

element :: String -> [HTML.Attribute String] -> [HTML.Node String] -> HTML.Node String
element = HTML.Element

attribute :: String -> [HTML.AttributePart String] -> HTML.Attribute String
attribute = HTML.Attribute

textPart :: String -> HTML.AttributePart String
textPart = HTML.AttributeText
