module Unison.Test.Util.Pretty
  ( test,
  )
where

import Control.Monad
import Data.String (fromString)
import EasyTest
import Unison.Util.Pretty qualified as Pretty

test :: Test ()
test =
  scope "util.pretty" . tests $
    [ scope "Delta.Semigroup.<>.associative" $ do
        replicateM_ 100 $ do
          d1 <- randomDelta
          d2 <- randomDelta
          d3 <- randomDelta
          expect' $ (d1 <> d2) <> d3 == d1 <> (d2 <> d3)
        ok,
      scope "indentAfterNewline.delta-matches-rendered-text" $ do
        replicateM_ 100 $ do
          ss <- replicateM 3 randomString
          let p = Pretty.indentN 2 . Pretty.indentN 3 $ foldMap fromString ss :: Pretty.Pretty String
          expect' $ Pretty.delta p == Pretty.delta (fromString (Pretty.render 0 p) :: Pretty.Pretty String)
        ok,
      scope "indentAfterNewline.nested" $
        expectEqual
          "a\n  b\n    c\n  d"
          ( Pretty.render 80 $
              Pretty.group ("a" <> Pretty.indentAfterNewline "  " ("\n" <> "b" <> Pretty.indentAfterNewline "  " ("\n" <> "c") <> "\n" <> "d")) ::
              String
          ),
      scope "indentAfterNewline.in-breaking-branch" $
        expectEqual
          "xs =\n  aaaa\n  bbbb"
          ( Pretty.render 6 $
              Pretty.hang "xs =" (Pretty.lines ["aaaa", "bbbb"]) ::
              String
          )
    ]

randomDelta :: Test Pretty.Delta
randomDelta =
  Pretty.delta <$> randomPretty
  where
    randomPretty :: Test (Pretty.Pretty String)
    randomPretty =
      fromString <$> randomString

randomString :: Test String
randomString =
  replicateM 3 (pick ['x', 'y', 'z', '\n'])
