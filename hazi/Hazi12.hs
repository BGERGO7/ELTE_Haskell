module Hazi12 where

import Data.Char (isAlphaNum, isSpace, toLower)

validMinutes :: [Int] -> [Double]
validMinutes = map ((/ 60) . fromIntegral) . filter (>= 60)

yearsToReach :: Double -> Double -> Double -> Int
yearsToReach growthFactor target = length . takeWhile (< target) . iterate (* growthFactor)

slugify :: String -> String
slugify = map spaceToHyphen . unwords . words . filter (\ch -> isAlphaNum ch || isSpace ch) . map toLower
  where
    spaceToHyphen ' ' = '-'
    spaceToHyphen ch = ch

