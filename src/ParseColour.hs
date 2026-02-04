module ParseColour (
    parseColour,
    parseAlphaColour,
) where

import Data.Char
import Data.Colour
import Data.Colour.RGBSpace
import Data.Colour.RGBSpace.HSL
import Data.Colour.SRGB
import Data.Maybe
import Data.Word
import Text.ParserCombinators.ReadP
import Text.Read (readMaybe)

parseColour :: String -> Maybe (Colour Double)
parseColour = runParser colourP
parseAlphaColour :: String -> Maybe (AlphaColour Double)
parseAlphaColour = runParser alphaColourP
runParser :: ReadP a -> String -> Maybe a
runParser p s = fst <$> listToMaybe (readP_to_S (p <* eof) s)

colourP :: ReadP (Colour Double)
colourP = hexColourP <++ rgbP <++ hslP
alphaColourP :: ReadP (AlphaColour Double)
alphaColourP = hexAlphaColourP <++ (opaque <$> colourP) <++ rgbaP <++ hslaP

rgbP :: ReadP (Colour Double)
rgbP = do
    funcName "rgb"
    (r, g, b) <- parens $ tuple3 wordP wordP wordP
    pure $ sRGB (toFrac r) (toFrac g) (toFrac b)
  where
    toFrac n = fromIntegral n / 255
rgbaP :: ReadP (AlphaColour Double)
rgbaP = do
    funcName "rgba"
    (r, g, b, a) <- parens $ tuple4 wordP wordP wordP alphaP
    pure $ sRGB (toFrac r) (toFrac g) (toFrac b) `withOpacity` a
  where
    toFrac n = fromIntegral n / 255

hslP :: ReadP (Colour Double)
hslP = do
    funcName "hsl"
    (h, s, l) <- parens $ tuple3 numberP percentP percentP
    pure $ hslToColour h s l
hslaP :: ReadP (AlphaColour Double)
hslaP = do
    funcName "hsla"
    (h, s, l, a) <- parens $ tuple4 numberP percentP percentP alphaP
    pure $ hslToColour h s l `withOpacity` a
hslToColour :: Double -> Double -> Double -> Colour Double
hslToColour h s l = uncurryRGB sRGB (hsl h s l)

funcName :: String -> ReadP ()
funcName name = do
    s <- count (length name) get
    if map toLower s == name then pure () else pfail

parens :: ReadP a -> ReadP a
parens p = char '(' *> skipSpaces *> p <* skipSpaces <* char ')'

sep :: ReadP ()
sep = skipSpaces *> optional (char ',') *> skipSpaces

alphaSep :: ReadP ()
alphaSep = skipSpaces *> (char '/' <++ char ',') *> skipSpaces *> pure ()

tuple3 :: ReadP a -> ReadP b -> ReadP c -> ReadP (a, b, c)
tuple3 pa pb pc = (,,) <$> pa <* sep <*> pb <* sep <*> pc

tuple4 :: ReadP a -> ReadP b -> ReadP c -> ReadP d -> ReadP (a, b, c, d)
tuple4 pa pb pc pd = (,,,) <$> pa <* sep <*> pb <* sep <*> pc <* alphaSep <*> pd

wordP :: ReadP Word8
wordP = do
    n <- numberP
    let i = round n :: Integer
    if i >= 0 && i <= 255 then pure (fromIntegral i) else pfail

percentP :: ReadP Double
percentP = do
    n <- numberP
    _ <- char '%'
    pure $ n / 100

alphaP :: ReadP Double
alphaP =
    percentP <++ do
        n <- numberP
        if n >= 0 && n <= 1 then pure n else pfail

numberP :: ReadP Double
numberP = do
    sign <- option 1 $ char '-' *> pure -1
    intPart <- munch1 isDigit
    fracPart <- option "" $ char '.' *> munch1 isDigit
    let s = intPart <> if null fracPart then "" else '.' : fracPart
    case readMaybe s of
        Nothing -> pfail
        Just s' -> pure $ sign * s'

hexColourP :: ReadP (Colour Double)
hexColourP = do
    _ <- char '#'
    cs <- many1 $ satisfy isHexDigit
    case cs of
        [r, g, b] -> pure $ sRGB24 (hexDouble r) (hexDouble g) (hexDouble b)
        [r1, r2, g1, g2, b1, b2] -> pure $ sRGB24 (hexPair r1 r2) (hexPair g1 g2) (hexPair b1 b2)
        _ -> pfail

hexAlphaColourP :: ReadP (AlphaColour Double)
hexAlphaColourP = do
    _ <- char '#'
    cs <- many1 $ satisfy isHexDigit
    case cs of
        [r, g, b, a] ->
            pure $ sRGB24 (hexDouble r) (hexDouble g) (hexDouble b) `withOpacity` toAlpha (hexDouble a)
        [r1, r2, g1, g2, b1, b2, a1, a2] ->
            pure $ sRGB24 (hexPair r1 r2) (hexPair g1 g2) (hexPair b1 b2) `withOpacity` toAlpha (hexPair a1 a2)
        _ -> pfail
  where
    toAlpha w = fromIntegral w / 255

hexDouble :: Char -> Word8
hexDouble c = let d = digitToInt c in fromIntegral (d * 16 + d)

hexPair :: Char -> Char -> Word8
hexPair c1 c2 = fromIntegral (digitToInt c1 * 16 + digitToInt c2)
