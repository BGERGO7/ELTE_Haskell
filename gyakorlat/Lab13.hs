module Lab13 where

import Data.List (isPrefixOf, tails)

points :: Integral a => [(String, a, a)] -> [(String, a)]
points results = filter (\(_,point) -> point > 0)
     [ (name, 100 - time `div` 2 - point)  | 
                (name, time, point) <- results, point /= 100]

type Apple = (Bool, Int)
type Tree = [Apple]
type Garden = [Tree]

ryuksApples :: Garden -> Int
ryuksApples garden =
    length (filter (\(ripe, height) -> ripe && height <= 3) (concat garden))

doesContain :: String -> String -> Bool
doesContain [] _ = True
doesContain _ [] = False
doesContain (x:xs) (y:ys)
    | x == y = doesContain xs ys
    | otherwise = doesContain (x:xs) ys

barbie :: [String] -> String
barbie szoknyak = keres 1 szoknyak
  where
    keres _ [] = "farmer"
    keres index (szin:maradek)
      | szin == "rozsaszin" = szin
      | index `mod` 2 == 0 && szin /= "fekete" = szin
      | otherwise = keres (index + 1) maradek

firstValid :: [a -> Bool] -> a -> Maybe Int
firstValid bs x = firstValid' bs x 0 where
    firstValid' [] _ ind = Nothing
    firstValid' (b:bs) x ind
        | b x == True = Just ind
        | otherwise = firstValid' bs x (ind + 1)

--combineListsIf :: (a -> b -> Bool) -> (a -> b -> c) -> [a] -> [b] -> [c]


data Line = Bus Integer [String] | Tram Integer [String] deriving (Eq, Show)

whichBusStop :: String -> [Line] -> [Integer]
whichBusStop stop ls = [num | (Bus num stops) <- ls, stop `elem` stops]

-- rekurzivan
{-
whichBusStop _ [] = []
whichBusStop stop (Bus num stops:ls)
    | stop `elem` stops = num : whichBusStop stop ls
    | otherwise = whichBusStop stop ls
whichBusStop stop (_:ls) = whichBusStop stop ls
-}

isReservable :: Int -> String -> Bool
isReservable needed seats
    | needed <= 0 = True
    | otherwise = any (isPrefixOf (replicate needed 'x')) (tails seats)
