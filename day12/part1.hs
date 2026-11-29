import Data.List
import Data.List.Split
import Data.Maybe
import Text.Read

data Tree = Tree {wide :: Int, long :: Int, presents :: [Int]} deriving Show

parseDims :: String -> Maybe (Int, Int)
parseDims s =
    case (map readMaybe . splitOn "x" . init $ s) :: [Maybe Int] of
        [Just w, Just h] -> Just (w, h)
        _ -> Nothing

parseTree :: String -> Maybe Tree
parseTree s =
    case dims of
        Just (w, h) -> Just $ Tree w h counts
        Nothing -> Nothing
    where
        (rawDims, rawCounts) = splitAt 1 . words $ s
        dims =
            case rawDims of
                [s] -> parseDims s
                _ -> Nothing
        counts = mapMaybe readMaybe rawCounts

parseTrees :: String -> [Tree]
parseTrees = mapMaybe parseTree . lines

fitsEasy :: Tree -> Bool
fitsEasy t = area >= (sum $ presents t)
    where area = product . map (`div` 3) $ [wide t, long t]

fitsLiquid :: [Int] -> Tree -> Bool
fitsLiquid sizes t = area >= filled
    where
        area = wide t * long t
        filled = sum $ zipWith (*) sizes (presents t)

-- for now, just the liquid area
parseShape :: String -> Int
parseShape = length . filter (=='#')

parseInput :: String -> ([Int], [Tree])
parseInput s = (map parseShape . init $ blocks, parseTrees . last $ blocks)
    where blocks = splitOn "\n\n" s

roughCases :: ([Int], [Tree]) -> ([Tree], [Tree], [Tree])
roughCases (shapes, trees) = (trivial, contingent, impossible)
    where
        (trivial, nonTrivial) = partition fitsEasy trees
        (contingent, impossible) = partition (fitsLiquid shapes) nonTrivial

main :: IO ()
main = interact (show . parseInput)
