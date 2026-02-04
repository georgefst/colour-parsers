module ParseColour (
    parseColour,
    parseAlphaColour,
) where

import Data.Char (digitToInt, isDigit, isHexDigit, toLower)
import Data.Colour (AlphaColour, Colour, withOpacity)
import Data.Colour.RGBSpace (uncurryRGB)
import Data.Colour.RGBSpace.HSL (hsl)
import Data.Colour.SRGB (sRGB, sRGB24)
import Data.Fixed (mod')
import Data.Maybe (listToMaybe)
import Data.Word (Word8)
import Text.ParserCombinators.ReadP
import Text.Read (readMaybe)

-- Public API

parseColour :: String -> Maybe (Colour Double)
parseColour = runParser colourP

parseAlphaColour :: String -> Maybe (AlphaColour Double)
parseAlphaColour = runParser alphaColourP

runParser :: ReadP a -> String -> Maybe a
runParser p = fmap fst . listToMaybe . readP_to_S (p <* eof)

-- Colour parsers

colourP :: ReadP (Colour Double)
colourP = hexColourP <++ rgbP <++ hslP <++ namedColourP

alphaColourP :: ReadP (AlphaColour Double)
alphaColourP =
    hexAlphaColourP
        <++ rgbaP
        <++ hslaP
        <++ fmap (`withOpacity` 1) colourP

-- RGB/RGBA parsers

rgbP :: ReadP (Colour Double)
rgbP = do
    matchCI "rgb"
    (r, g, b) <- parens $ args3 argP argP argP
    maybe pfail pure $ mkRgb r g b

rgbaP :: ReadP (AlphaColour Double)
rgbaP = do
    matchCI "rgba"
    (r, g, b, a) <- parens $ args4 argP argP argP alphaArgP
    maybe pfail pure $ do
        c <- mkRgb r g b
        pure $ c `withOpacity` a

mkRgb :: Arg -> Arg -> Arg -> Maybe (Colour Double)
mkRgb r g b = do
    [r', g', b'] <- traverse toRgbWord8 [r, g, b]
    pure $ sRGB24 r' g' b'

-- HSL/HSLA parsers

hslP :: ReadP (Colour Double)
hslP = do
    matchCI "hsl"
    (h, s, l) <- parens $ args3 hueArgP argP argP
    maybe pfail pure $ mkHsl h s l

hslaP :: ReadP (AlphaColour Double)
hslaP = do
    matchCI "hsla"
    (h, s, l, a) <- parens $ args4 hueArgP argP argP alphaArgP
    maybe pfail pure $ do
        c <- mkHsl h s l
        pure $ c `withOpacity` a

mkHsl :: Double -> Arg -> Arg -> Maybe (Colour Double)
mkHsl h s l = do
    s' <- toSL s
    l' <- toSL l
    pure $ uncurryRGB sRGB (hsl h s' l')

-- Named colours

namedColourP :: ReadP (Colour Double)
namedColourP = choice
    [ matchCI "black" *> pure (sRGB24 0 0 0)
    , matchCI "white" *> pure (sRGB24 255 255 255)
    , matchCI "red" *> pure (sRGB24 255 0 0)
    , matchCI "green" *> pure (sRGB24 0 255 0)
    , matchCI "blue" *> pure (sRGB24 0 0 255)
    ]

-- Hex colour parsers (3/6 for opaque, 4/8 for alpha)

hexColourP :: ReadP (Colour Double)
hexColourP = do
    ds <- hexDigitsP
    case ds of
        [r, g, b] -> pure $ sRGB24 (dup r) (dup g) (dup b)
        [r1, r2, g1, g2, b1, b2] -> pure $ sRGB24 (pair r1 r2) (pair g1 g2) (pair b1 b2)
        _ -> pfail

hexAlphaColourP :: ReadP (AlphaColour Double)
hexAlphaColourP = do
    ds <- hexDigitsP
    case ds of
        [r, g, b, a] -> pure $ sRGB24 (dup r) (dup g) (dup b) `withOpacity` toAlpha (dup a)
        [r1, r2, g1, g2, b1, b2, a1, a2] -> pure $ sRGB24 (pair r1 r2) (pair g1 g2) (pair b1 b2) `withOpacity` toAlpha (pair a1 a2)
        _ -> pfail

hexDigitsP :: ReadP [Int]
hexDigitsP = char '#' *> many1 (digitToInt <$> satisfy isHexDigit)

dup :: Int -> Word8
dup d = fromIntegral (d * 16 + d)

pair :: Int -> Int -> Word8
pair d1 d2 = fromIntegral (d1 * 16 + d2)

toAlpha :: Word8 -> Double
toAlpha w = fromIntegral w / 255

-- Argument types and parsing

data Arg = Raw Double | Percent Double
    deriving (Eq, Show)

argP :: ReadP Arg
argP = do
    n <- numberP
    pct <- option False (char '%' *> pure True)
    pure $ if pct then Percent n else Raw n

hueArgP :: ReadP Double
hueArgP = do
    n <- numberP
    skipSpaces
    mUnit <- option Nothing (Just <$> angleUnit)
    case mUnit of
        Nothing ->
            -- Bare number: must be in [0, 360]
            if n >= 0 && n <= 360 then pure n else pfail
        Just factor ->
            -- With unit: convert and wrap
            pure $ mod' (n * factor) 360
  where
    angleUnit = choice
        [ matchCI "deg" *> pure 1
        , matchCI "rad" *> pure (180 / pi)
        , matchCI "grad" *> pure 0.9
        , matchCI "turn" *> pure 360
        ]

alphaArgP :: ReadP Double
alphaArgP = do
    n <- numberP
    pct <- option False (char '%' *> pure True)
    pure $ if pct then n / 100 else n

-- Argument conversion

toRgbWord8 :: Arg -> Maybe Word8
toRgbWord8 (Raw n)
    | n >= 0 && n <= 255 = Just (round n)
    | otherwise = Nothing
toRgbWord8 (Percent p)
    | p >= 0 && p <= 100 = Just (round (p * 255 / 100))
    | otherwise = Nothing

toSL :: Arg -> Maybe Double
toSL (Percent p)
    | p >= 0 && p <= 100 = Just (p / 100)
    | otherwise = Nothing
toSL (Raw n)
    -- CSS-compliant: bare number treated as percentage (0.9 = 0.9%, not 90%)
    | n >= 0 && n <= 100 = Just (n / 100)
    | otherwise = Nothing

-- Separator handling with consistency (comma or space, must be consistent)

data Sep = Comma | Space
    deriving (Eq)

-- Parse first separator (determines style)
firstSep :: ReadP Sep
firstSep = do
    skipSpaces
    sep <- option Space (Comma <$ char ',')
    skipSpaces
    pure sep

-- Parse subsequent separator (must match first)
nextSep :: Sep -> ReadP ()
nextSep Comma = skipSpaces *> char ',' *> skipSpaces *> pure ()
nextSep Space = skipSpaces1

-- Skip at least one space
skipSpaces1 :: ReadP ()
skipSpaces1 = satisfy (== ' ') *> skipSpaces

-- Parse 3 arguments with consistent separators
args3 :: ReadP a -> ReadP b -> ReadP c -> ReadP (a, b, c)
args3 pa pb pc = do
    a <- pa
    sep <- firstSep
    b <- pb
    nextSep sep
    c <- pc
    pure (a, b, c)

-- Parse 4 arguments with consistent separators
args4 :: ReadP a -> ReadP b -> ReadP c -> ReadP d -> ReadP (a, b, c, d)
args4 pa pb pc pd = do
    a <- pa
    sep <- firstSep
    b <- pb
    nextSep sep
    c <- pc
    nextSep sep
    d <- pd
    pure (a, b, c, d)

-- Primitives

matchCI :: String -> ReadP ()
matchCI s = mapM_ (\c -> satisfy ((== toLower c) . toLower)) s

parens :: ReadP a -> ReadP a
parens p = char '(' *> skipSpaces *> p <* skipSpaces <* char ')'

numberP :: ReadP Double
numberP = do
    sign <- option 1 (char '-' *> pure (-1))
    intPart <- munch1 isDigit
    fracPart <- option "" (char '.' *> munch1 isDigit)
    let s = intPart ++ if null fracPart then "" else '.' : fracPart
    maybe pfail (pure . (sign *)) $ readMaybe s
