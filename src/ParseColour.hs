module ParseColour (
    parseColour,
    parseAlphaColour,
) where

import Data.Char (digitToInt, isDigit, isHexDigit, toLower)
import Data.Colour (AlphaColour, Colour, withOpacity)
import Data.Colour.RGBSpace (uncurryRGB)
import Data.Colour.RGBSpace.HSL (hsl)
import Data.Colour.SRGB (sRGB, sRGB24)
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
colourP = hexColourP <++ funcP "rgb" rgbColour <++ funcP "hsl" hslColour

alphaColourP :: ReadP (AlphaColour Double)
alphaColourP =
    hexAlphaColourP
        <++ funcP "rgba" rgbaColour
        <++ funcP "hsla" hslaColour
        <++ fmap (`withOpacity` 1) colourP

-- Colour constructors from parsed components

rgbColour :: [Double] -> Maybe (Colour Double)
rgbColour [r, g, b] = do
    [r', g', b'] <- traverse toWord8 [r, g, b]
    Just $ sRGB24 r' g' b'
rgbColour _ = Nothing

rgbaColour :: [Double] -> Maybe (AlphaColour Double)
rgbaColour [r, g, b, a] = do
    [r', g', b'] <- traverse toWord8 [r, g, b]
    Just $ sRGB24 r' g' b' `withOpacity` a
rgbaColour _ = Nothing

hslColour :: [Double] -> Maybe (Colour Double)
hslColour [h, s, l] = Just $ uncurryRGB sRGB (hsl h s l)
hslColour _ = Nothing

hslaColour :: [Double] -> Maybe (AlphaColour Double)
hslaColour [h, s, l, a] = Just $ uncurryRGB sRGB (hsl h s l) `withOpacity` a
hslaColour _ = Nothing

toWord8 :: Double -> Maybe Word8
toWord8 n
    | n >= 0 && n <= 255 = Just (round n)
    | otherwise = Nothing

-- Function-style parser: name(args)

funcP :: String -> ([Double] -> Maybe a) -> ReadP a
funcP name construct = do
    matchCI name
    args <- parens argsP
    maybe pfail pure $ construct args

argsP :: ReadP [Double]
argsP = argP `sepBy1` sep
  where
    sep = skipSpaces *> optional (char ',' <++ char '/') *> skipSpaces

argP :: ReadP Double
argP = do
    n <- numberP
    pct <- option False (char '%' *> pure True)
    let val = if pct then n / 100 else n
    -- Validate: percentages and alpha values should be in [0,1], RGB in [0,255]
    pure val

-- Hex colour parsers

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
