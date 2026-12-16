{-# LANGUAGE CPP               #-}
{-# LANGUAGE OverloadedStrings #-}

#include "version-compatibility-macros.h"

module StripTrailingSpace (testStripTrailingSpace) where



import           Data.Text (Text)
import qualified Data.Text as T

import Prettyprinter
import Prettyprinter.Render.Text
import Prettyprinter.Render.Util.StackMachine

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck



box :: Text -> Text
box singleLine = unlines'
    [ "┌─" <> T.replicate (T.length singleLine) "─" <> "─┐"
    , "│ " <> singleLine <> " │"
    , "└─" <> T.replicate (T.length singleLine) "─" <> "─┘"
    ]

bbox :: Text -> Text
bbox singleLine = unlines'
    [ "╔═" <> T.replicate (T.length singleLine) "═" <> "═╗"
    , "║ " <> singleLine <> " ║"
    , "╚═" <> T.replicate (T.length singleLine) "═" <> "═╝"
    ]

testStripTrailingSpace :: TestTree
testStripTrailingSpace = testGroup "Stripping trailing space"
    [ testCase "No trailing space"
               (testStripping "No trailing space at all")
    , testCase "Single trailing space character"
               (testStripping ("Single trailing character" <> " "))
    , testCase "Space character inside"
               (testStripping ("Space character" <> " " <> "inside"))
    , testCase "Obvious trailing spaces"
               (testStripping ("Obvious trailing space" <> "   "))
    , testCase "Multiple spaces inside"
               (testStripping ("Multiple spaces" <> "    " <> "inside"))
    , testCase "Whitespace inside text"
               (testStripping "Whitespace inside text   ")
    , testCase "Indented blank line"
               (testStripping (nest 4 (vcat ["Indented blank line", "", "<end>"])))
    , testCase "Multiple indented blank lines"
               (testStripping (nest 4 (vcat ["Indented blank lines", "", "", "", "<end>"])))
    , testCase "Annotation"
               (testStripping (annotate () "Annotation with trailing space   "))
    , testCase "Document with annotation"
               (testStripping ("Here comes an" <> annotate () "annotation   " <> "and some trailing space again  " <> "  "))
    , testCase "Nested annotations"
               (testStripping ("A " <> annotate () ("nested   " <> annotate () "annotation ") <> "and some trailing space again  " <> "  "))
    , testCase "Stress test"
               (testStripping (nest 4 (vcat ["Stress test", "", "" <> annotate () "hello ", "", "world " <> "   ", annotate () "", "", "end"])))
    , testProperty "Agrees with stripping the rendered text"
                   strippingAgreesWithTextApi
    ]

strippingAgreesWithTextApi :: Property
strippingAgreesWithTextApi = forAll unannotatedStream (\sds ->
    let stripped = removeTrailingWhitespace sds
    in renderStrict stripped === stripLines (renderStrict sds)
       .&&. counterexample ("Wrong text length in " ++ show stripped)
                           (textLengthsAreCorrect stripped))
  where
    stripLines = unlines' . map (T.dropWhileEnd (== ' ')) . T.splitOn "\n"

    textLengthsAreCorrect sds = case sds of
        SFail           -> True
        SEmpty          -> True
        SChar _ rest    -> textLengthsAreCorrect rest
        SText l t rest  -> l == T.length t && textLengthsAreCorrect rest
        SLine _ rest    -> textLengthsAreCorrect rest
        SAnnPush _ rest -> textLengthsAreCorrect rest
        SAnnPop rest    -> textLengthsAreCorrect rest

-- | Streams with plenty of spaces in all the places where they can occur.
unannotatedStream :: Gen (SimpleDocStream ())
unannotatedStream = foldr ($) SEmpty <$> listOf element
  where
    element = oneof
        [ SChar <$> elements " x"
        , (\t -> SText (T.length t) t) <$> elements ["", " ", "  ", "x", "x ", " x", "x  x", "x  "]
        , SLine <$> choose (0, 3) ]

testStripping :: Doc ann -> Assertion
testStripping doc = case hasTrailingWhitespace (render removeTrailingWhitespace doc) of
    False -> pure ()
    True  -> (assertFailure . T.unpack . T.unlines)
        [ bbox "Input is not stripped correctly!"
        , ""
        , box "Rendered/stripped:"
        , (revealSpaces . render removeTrailingWhitespace) doc
        , ""
        , box "Rendered/unstripped:"
        , (revealSpaces . render id) doc
        , ""
        , box "Rendered/unstripped, later stripped via Text API:"
        , (revealSpaces . removeTrailingSpaceText . render id) doc ]
  where

    render :: (SimpleDocStream ann -> SimpleDocStream ann) -> Doc ann -> Text
    render f = renderSimplyDecorated id (const "<ann>") (const "</ann>") . f . layoutPretty defaultLayoutOptions

    removeTrailingSpaceText :: Text -> Text
    removeTrailingSpaceText = unlines' . map T.stripEnd . T.lines

    hasTrailingWhitespace :: Text -> Bool
    hasTrailingWhitespace x = removeTrailingSpaceText x /= x

    revealSpaces :: Text -> Text
    revealSpaces = T.map (\x -> if x == ' ' then '␣' else x)

-- Text.unlines appends a trailing whitespace, so T.unlines . T.lines /= id
unlines' :: [Text] -> Text
unlines' = T.intercalate (T.singleton '\n')
