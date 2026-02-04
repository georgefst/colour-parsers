module Main (main) where

import Data.Colour
import Data.Colour.RGBSpace
import Data.Colour.RGBSpace.HSL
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
        "tests"
        [ testGroup
            "opaque"
            let p = parseColour
             in [ testGroup
                    "rgb"
                    [ yes "basic" p "rgb(255, 100, 0)" $ sRGB24 255 100 0
                    , yes "no spaces" p "rgb(0,0,0)" $ sRGB24 0 0 0
                    , yes "extra spaces" p "rgb( 1 , 1 , 1 )" $ sRGB24 1 1 1
                    , yes "no commas" p "rgb(255 128 0)" $ sRGB24 255 128 0
                    , yes "upper case" p "RGB(100 100 100)" $ sRGB24 100 100 100
                    , yes "mixed case" p "RgB(100 100 100)" $ sRGB24 100 100 100
                    , yes "fractional" p "rgb(0 1 200.8)" $ sRGB24 0 1 201
                    , yes "percentage" p "rgb(255 50% 0)" $ sRGB24 255 128 0
                    , no "missing comma" p "rgb(256, 0 0)"
                    , no "missing comma start" p "rgb(256 0, 0)"
                    , no "too high" p "rgb(256 0 0)"
                    , no "too low" p "rgb(0, -1, 0)"
                    ]
                , testGroup
                    "hsl"
                    [ yes "basic" p "hsl(0 100% 50%)" $ sRGB 1 0 0
                    , yes "green" p "hsl(120 100% 50%)" $ sRGB 0 1 0
                    , yes "blue" p "hsl(240 100% 50%)" $ sRGB 0 0 1
                    , yes "orange" p "hsl(28 90% 32%)" $ uncurryRGB sRGB $ hsl 28 0.9 0.32
                    , yes "fraction" p "hsl(28, 0.9, 0.32)" $ uncurryRGB sRGB $ hsl 28 0.009 0.0032
                    , yes "one" p "hsl(28, 1, 32%)" $ uncurryRGB sRGB $ hsl 28 0.01 0.32
                    , yes "deg" p "hsl(28deg, 100, 32%)" $ uncurryRGB sRGB $ hsl 28 1 0.32
                    , yes "rad" p "hsl(3.141592653589793rad, 100, 32%)" $ uncurryRGB sRGB $ hsl 180 1 0.32
                    , yes "grad" p "hsl(250grad, 100, 32%)" $ uncurryRGB sRGB $ hsl 225 1 0.32
                    , yes "turn" p "hsl(100.1turn, 100, 32%)" $ uncurryRGB sRGB $ hsl 36 1 0.32
                    , yes "unit with comma" p "hsl(100.1 turn, 100, 32%)" $ uncurryRGB sRGB $ hsl 36 1 0.32
                    , yes "unit without space" p "hsl(100.1turn 100 32%)" $ uncurryRGB sRGB $ hsl 36 1 0.32
                    , no "unit missing comma" p "hsl(100.1turn 100, 32%)"
                    , no "too low" p "hsl(-1, 0, 0)"
                    , no "too high" p "hsl(361, 0, 0)"
                    ]
                , testGroup
                    "hex"
                    [ yes "black" p "#000000" $ sRGB24 0 0 0
                    , yes "white" p "#ffffff" $ sRGB24 255 255 255
                    , yes "red" p "#ff0000" $ sRGB24 255 0 0
                    , yes "upper case" p "#AABBCC" $ sRGB24 0xAA 0xBB 0xCC
                    , yes "mixed case" p "#aaBbcC" $ sRGB24 0xAA 0xBB 0xCC
                    , yes "short black" p "#000" $ sRGB24 0 0 0
                    , yes "short white" p "#fff" $ sRGB24 255 255 255
                    , yes "short red" p "#F00" $ sRGB24 255 0 0
                    , no "bad length" p "#0000"
                    ]
                , testGroup
                    "name"
                    [ yes "black" p "black" $ sRGB24 0 0 0
                    , yes "white" p "white" $ sRGB 1 1 1
                    , yes "red" p "red" $ sRGB 1 0 0
                    , yes "green" p "green" $ sRGB 0 1 0
                    , yes "blue" p "blue" $ sRGB 0 0 1
                    , no "orange" p "orange"
                    ]
                ]
        , testGroup
            "alpha"
            let p = parseAlphaColour
             in [ testGroup
                    "rgb"
                    [ yes "basic" p "rgba(255 0 0 0.5)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    , yes "upper case" p "RGBA(255 0 0 0.5)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    , yes "mixed case" p "rGbA(255 0 0 0.5)" $ sRGB24 255 0 0 `withOpacity` 0.5
                    , yes "no alpha" p "rgb(255 0 0)" $ sRGB24 255 0 0 `withOpacity` 1
                    , yes "percentage" p "rgba(255 0 0 42%)" $ sRGB24 255 0 0 `withOpacity` 0.42
                    , yes "transparent" p "rgba(255 0 0 0)" $ sRGB24 0 0 0 `withOpacity` 0
                    ]
                , testGroup
                    "hsl"
                    [ yes "basic" p "hsla(0, 100%, 50%, 0.5)" $ sRGB 1 0 0 `withOpacity` 0.5
                    , yes "percentage" p "hsla(0, 100%, 50%, 10%)" $ sRGB 1 0 0 `withOpacity` 0.1
                    , yes "transparent" p "hsla(4, 5%, 6%, 0)" $ sRGB 3 2 1 `withOpacity` 0
                    ]
                , testGroup
                    "hex"
                    [ yes "opaque" p "#ff0000ff" $ sRGB24 255 0 0 `withOpacity` 1
                    , yes "half" p "#ff000080" $ sRGB24 255 0 0 `withOpacity` (128 / 255)
                    , yes "transparent" p "#ff000000" $ sRGB24 255 0 0 `withOpacity` 0
                    , yes "opaque short" p "#f00f" $ sRGB24 255 0 0 `withOpacity` 1
                    , yes "half short" p "#f008" $ sRGB24 255 0 0 `withOpacity` (0x88 / 255)
                    , yes "transparent short" p "#F000" $ sRGB24 255 0 0 `withOpacity` 0
                    , no "bad length" p "#00000"
                    ]
                ]
        ]

yes :: (Eq a, Show a) => Text -> (String -> Maybe a) -> String -> a -> TestTree IO ()
yes name parse input expected =
    testGroup
        name
        [ testLazy
            "parse"
            (noDep $ maybe (assertFailure "parse failure") pure $ parse input)
            [testNoChildren "equal" $ assertEqual expected]
        ]

no :: (Eq a, Show a) => Text -> (String -> Maybe a) -> String -> TestTree IO ()
no name parse input = testNoChildren name $ noDep $ assertEqual Nothing $ parse input

-- TODO upstream these to test-lib in some form
noDep :: Test m a -> () -> Test m a
noDep t () = t
testNoChildren :: Text -> (a -> Test m ()) -> TestTree m a
testNoChildren a f = test a f []
testGroup :: (Monad m) => Text -> [TestTree m ()] -> TestTree m a
testGroup name = test name \_ -> pure ()
