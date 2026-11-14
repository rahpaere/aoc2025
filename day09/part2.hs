import Data.List

type Point = (Int, Int)

parseCoords :: String -> Point
parseCoords s = read $ concat ["(", s, ")"]

adjacentPairs :: [Point] -> [(Point, Point)]
adjacentPairs [] = []
adjacentPairs [_] = []
adjacentPairs (a:b:points) = (a, b):adjacentPairs (b:points)

makeLoop :: [a] -> [a]
makeLoop [] = []
makeLoop all@(x:xs) = all ++ [x]

allRects :: [Point] -> [(Point, Point)]
allRects points =
    [((min x1 x2, min y1 y2), (max x1 x2, max y1 y2))
     | p1@(x1, y1) <- points, p2@(x2, y2) <- points, p1 < p2]

rectArea :: (Point, Point) -> Int
rectArea ((x1, y1), (x2, y2)) = (x2 - x1 + 1) * (y2 - y1 + 1)

overlap :: Int -> Int -> Int -> Int -> Bool
overlap startA endA startB endB = endA > startB && endB > startA

crosses :: (Point, Point) -> (Point, Point) -> Bool
crosses ((x1, y1), (x2, y2)) ((x3, y3), (x4, y4)) =
    overlap x1 x2 startX endX && overlap y1 y2 startY endY
    where
        startX = min x3 x4
        startY = min y3 y4
        endX = max x3 x4
        endY = max y3 y4

inRange :: Int -> Int -> Int -> Bool
inRange a b c = min a b < c && c < max a b

{- It is actually possible to construct a space-filling curve that has
lines intersecting a rectangle but still filling it.  I believe this is
adequate for the paths used in the sample and my input. -}
fills :: [Point] -> (Point, Point) -> Bool
fills points rect = not . any (crosses rect) $ adjacentPairs points

-- got 4748550468 but that's too high, so maybe I do need a better test

main :: IO ()
main = do
    points <- makeLoop <$> map parseCoords <$> lines <$> getContents
    print . maximum . map (\r -> (rectArea r, r)) . filter (fills points) . allRects $ points
