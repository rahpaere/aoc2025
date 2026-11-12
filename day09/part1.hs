import Data.List

parseCoords :: String -> (Int, Int)
parseCoords s = read $ concat ["(", s, ")"]

rectArea :: (Int, Int) -> (Int, Int) -> Int
rectArea (x1, y1) (x2, y2) = abs $ dx * dy
    where dx = x1 - x2 + 1; dy = y1 - y2 + 1

main :: IO ()
main = do
    points <- map parseCoords <$> lines <$> getContents
    print . maximum $ [(rectArea a b, a, b) | a <- points, b <- points]
