{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Main(main) where

import Data.Maybe (fromMaybe)

import Data.Map (Map)
import qualified Data.Map as Map

import Data.Aeson
import qualified Data.Aeson.KeyMap as Aeson
import Data.Foldable (maximumBy)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Vector (Vector)
import qualified Data.Vector as V

import Data.Bifunctor (first)
import Text.Printf (printf)
-- Helper to format output using printf
formatResult :: (Text, Int, Int) -> (Text, Int) -> Text
formatResult (sefer, perek, passuk) (word, value) =
  T.pack $ printf "%s %d:%d %s %d" (T.unpack sefer) perek passuk (T.unpack word) value

main :: IO ()
main =
  chumashim
    >>= T.putStrLn
      . (\(ref, result) -> formatResult ref result)
      . maximumBy (comparing $ snd . snd)
      . Map.mapWithKey
        ( \sefer ->
            first (\(perek, passuk) -> (sefer, perek, passuk))
              . maximumBy (comparing $ snd . snd)
              . V.imap
                ( \perek ->
                    first (perek,)
                      . maximumBy (comparing $ snd . snd)
                      . V.imap
                        ( \passuk ->
                            (passuk,)
                              . maximumBy (comparing snd)
                              . fmap (\word -> (word, wordGematria word))
                              . T.split (`elem` [' ', '־'])
                        )
                )
        )

wordGematria :: Text -> Int
wordGematria = T.foldr (\c -> (charGematria c +)) 0

charGematria :: Char -> Int
charGematria = fromMaybe 0 . flip Map.lookup charGematrias

charGematrias :: Map Char Int
charGematrias =
  Map.fromList
    [ ('א', 1)
    , ('ב', 2)
    , ('ג', 3)
    , ('ד', 4)
    , ('ה', 5)
    , ('ו', 6)
    , ('ז', 7)
    , ('ח', 8)
    , ('ט', 9)
    , ('י', 10)
    , ('כ', 20)
    , ('ל', 30)
    , ('מ', 40)
    , ('נ', 50)
    , ('ס', 60)
    , ('ע', 70)
    , ('פ', 80)
    , ('צ', 90)
    , ('ק', 100)
    , ('ר', 200)
    , ('ש', 300)
    , ('ת', 400)
    , ('ך', 20)
    , ('ם', 40)
    , ('ן', 50)
    , ('ף', 80)
    , ('ץ', 90)
    ]

chumashSources :: [String]
chumashSources =
  [ "bereshis.json"
  , "shemos.json"
  , "vayikra.json"
  , "bemidbar.json"
  , "devarim.json"
  ]

chumashim :: IO (Map Text (Vector (Vector Text)))
chumashim = Map.fromList <$> mapM loadChumash chumashSources
 where
  loadChumash :: String -> IO (Text, Vector (Vector Text))
  loadChumash path = do
    mval <- decodeFileStrict path
    case mval of
      Just (Object o) ->
        case (Aeson.lookup "heTitle" o, Aeson.lookup "text" o) of
          (Just (String chumash), Just (Array pesukim)) ->
            let parseText (String p) = Just p
                parseText _ = Nothing
            in pure (chumash, V.mapMaybe (\v -> case v of Array ps -> Just (V.mapMaybe parseText ps); _ -> Nothing) pesukim)
          _ -> fail $ "Invalid JSON structure in " ++ path ++ ": missing 'heTitle' or 'text'"
      _ -> fail $ "Invalid JSON root object in " ++ path
