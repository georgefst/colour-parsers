module Main (main) where

import Data.Colour
import Data.Colour.SRGB
import Data.Text (Text)
import Data.Text.Lazy.IO qualified as TL
import ParseColour
import TestLib

main :: IO ()
main =
    TL.putStr . displayTestResultsConsole (Just 60)
        =<< runTests TestRunnerOpts{regenerateGoldenFiles = False} () tests

tests :: TestTree IO ()
tests =
    testGroup
        "Tests"
        [ testGroup
            "opaque"
            let p = parseColour
             in [ testGroup
                    "rgb"
                    [ parseTest "basic" p "rgb(255, 128, 0)" $ sRGB24 255 128 0
                    , parseTest "no spaces" p "rgb(0,0,0)" $ sRGB24 0 0 0
                    , parseTest "extra spaces" p "rgb( 10 , 20 , 30 )" $ sRGB24 10 20 30
                    , parseTest "case insensitive" p "RGB(100, 100, 100)" $ sRGB24 100 100 100
                    , parseTest "fractional values" p "rgb(0, 1, 200.8)" $ sRGB24 0 1 201
                    , parseTest "space-separated" p "rgb(255 128 0)" $ sRGB24 255 128 0
                    , testNoChildren "out of range" $ noDep $ assert "parse failure" $ p "rgb(256, 0, 0)" == Nothing
                    ]
                , testGroup
                    "hsl"
                    [ parseTest "basic" p "hsl(0, 100%, 50%)" $ sRGB 1 0 0
                    , parseTest "no spaces" p "hsl(0,100%,50%)" $ sRGB 1 0 0
                    , parseTest "extra spaces" p "hsl( 0 , 100% , 50% )" $ sRGB 1 0 0
                    , parseTest "case insensitive" p "HSL(0, 100%, 50%)" $ sRGB 1 0 0
                    , parseTest "green" p "hsl(120, 100%, 50%)" $ sRGB 0 1 0
                    , parseTest "blue" p "hsl(240, 100%, 50%)" $ sRGB 0 0 1
                    ]
                , testGroup
                    "hex"
                    [ parseTest "black" p "#000000" $ sRGB24 0 0 0
                    , parseTest "white" p "#ffffff" $ sRGB24 255 255 255
                    , parseTest "red" p "#ff0000" $ sRGB24 255 0 0
                    , parseTest "uppercase" p "#AABBCC" $ sRGB24 0xAA 0xBB 0xCC
                    , parseTest "mixed case" p "#AaBbCc" $ sRGB24 0xAA 0xBB 0xCC
                    , parseTest "short black" p "#000" $ sRGB24 0 0 0
                    , parseTest "short white" p "#fff" $ sRGB24 255 255 255
                    , parseTest "short red" p "#f00" $ sRGB24 255 0 0
                    , parseTest "short mixed" p "#aBc" $ sRGB24 0xAA 0xBB 0xCC
                    ]
                ]
        , testGroup
            "alpha"
            let p = parseAlphaColour
             in [ testGroup
                    "RGB"
                    [ parseTest "basic" p "rgba(255, 0, 0, 0.5)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    , parseTest "alpha as percentage" p "rgba(255, 0, 0, 50%)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    , parseTest "no spaces" p "rgba(0,128,255,1)" $ sRGB24 0 128 255 `withOpacity` 1
                    , parseTest "case insensitive" p "RGBA(10, 20, 30, 0.1)" $ sRGB24 10 20 30 `withOpacity` 0.1
                    , parseTest "transparent" p "rgba(0, 0, 0, 0)" $ sRGB24 0 0 0 `withOpacity` 0
                    , parseTest "space-separated with /" p "rgba(255 0 0 / 0.5)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    ]
                , testGroup
                    "HSL"
                    [ parseTest "basic" p "hsla(0, 100%, 50%, 0.5)" $ sRGB 1 0 0 `withOpacity` 0.5
                    , parseTest "alpha as percentage" p "hsla(0, 100%, 50%, 10%)" $ sRGB 1 0 0 `withOpacity` 0.1
                    , parseTest "case insensitive" p "HSLA(0, 100%, 50%, 100%)" $ sRGB 1 0 0 `withOpacity` 1
                    , parseTest "no spaces" p "hsla(0,100%,50%,0.5)" $ sRGB 1 0 0 `withOpacity` 0.5
                    , parseTest "transparent" p "hsla(4, 5%, 6%, 0)" $ sRGB 1 2 3 `withOpacity` 0
                    ]
                , testGroup
                    "hex"
                    [ parseTest "8-digit opaque" p "#ff0000ff" $ sRGB24 255 0 0 `withOpacity` 1
                    , parseTest "8-digit half" p "#ff000080" $ sRGB24 255 0 0 `withOpacity` (128 / 255)
                    , parseTest "8-digit transparent" p "#ff000000" $ sRGB24 255 0 0 `withOpacity` 0
                    , parseTest "4-digit opaque" p "#f00f" $ sRGB24 255 0 0 `withOpacity` 1
                    , parseTest "4-digit half" p "#f008" $ sRGB24 255 0 0 `withOpacity` (0x88 / 255)
                    , parseTest "4-digit transparent" p "#f000" $ sRGB24 255 0 0 `withOpacity` 0
                    ]
                ]
        ]

parseTest :: (Eq a, Show a) => Text -> (String -> Maybe a) -> String -> a -> TestTree IO ()
parseTest name parse input expected =
    testGroup
        name
        [ testLazy
            "parse"
            (noDep $ maybe (assertFailure "parse failure") pure $ parse input)
            [testNoChildren "equal" $ assertEqual expected]
        ]

-- TODO upstream these to test-lib in some form
noDep :: Test m a -> () -> Test m a
noDep t () = t
testNoChildren :: Text -> (a -> Test m ()) -> TestTree m a
testNoChildren a f = test a f []
testGroup :: (Monad m) => Text -> [TestTree m ()] -> TestTree m a
testGroup name = test name \_ -> pure ()
