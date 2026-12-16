{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}

#include "version-compatibility-macros.h"

module StripTrailingSpace (testStripTrailingSpace) where



import           Data.Text (Text)
import qualified Data.Text as T

import Prettyprinter
import Prettyprinter.Render.Util.SimpleDocTree

import Test.Tasty
import Test.Tasty.QuickCheck



testStripTrailingSpace :: TestTree
testStripTrailingSpace = testProperty "Stripping trailing space agrees with stripping the rendered text"
                                      strippingAgreesWithTextApi

strippingAgreesWithTextApi :: Property
strippingAgreesWithTextApi = forAll spacyStream (\sds ->
    let stripped = removeTrailingWhitespace sds
    in render stripped === stripLines (render sds)
       .&&. counterexample ("Wrong text length in " ++ show stripped)
                           (textLengthsAreCorrect stripped))
  where
    -- Annotations and the spaces inside them must be kept, so they are rendered
    -- as other characters.
    render :: SimpleDocStream () -> Text
    render = renderSimplyDecorated id (\_ inner -> "[" <> T.replace " " "_" inner <> "]") . treeForm

    stripLines = T.intercalate "\n" . map (T.dropWhileEnd (== ' ')) . T.splitOn "\n"

    textLengthsAreCorrect sds = case sds of
        SFail           -> True
        SEmpty          -> True
        SChar _ rest    -> textLengthsAreCorrect rest
        SText l t rest  -> l == T.length t && textLengthsAreCorrect rest
        SLine _ rest    -> textLengthsAreCorrect rest
        SAnnPush _ rest -> textLengthsAreCorrect rest
        SAnnPop rest    -> textLengthsAreCorrect rest

-- | Streams with plenty of spaces in all the places where they can occur.
spacyStream :: Gen (SimpleDocStream ())
spacyStream = ($ SEmpty) <$> stream
  where
    stream = sized (\n -> foldr (.) id <$> listOf (element n))

    element n = oneof
        [ SChar <$> elements " x\t"
        , (\t -> SText (T.length t) t) <$> elements ["", " ", "  ", "x", "x ", " x", "x  x", "x  ", "x\t "]
        , SLine <$> choose (0, 3)
        , (\inner -> SAnnPush () . inner . SAnnPop) <$> resize (n `div` 4) stream ]
