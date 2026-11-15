import Data.Bits
import Data.List
import Data.List.Split

parseMachine :: String -> (Int, [Int])
parseMachine s = (parseIndicators indicators, map parseSchematic schematics)
    where
        parts = words s
        indicators = head parts
        schematics = init . drop 1 $ parts

parseSchematic :: String -> Int
parseSchematic = sum . map (shift 1 . read) . splitOn "," . init . drop 1

parseIndicators :: String -> Int
parseIndicators = sum . map (shift 1 . subtract 1) . elemIndices '#'

subLists :: [a] -> [[a]]
subLists [] = [[]]
subLists (x:xs) = map (x:) subxs ++ subxs
    where subxs = subLists xs

configs :: (Int, [Int]) -> [[Int]]
configs (indicators, schematics) =
    filter (\s -> foldl xor 0 s == indicators) . subLists $ schematics

solveMachine :: (Int, [Int]) -> Int
solveMachine = minimum . map length . configs

main :: IO ()
main = do
    machines <- map parseMachine . lines <$> getContents
    print . sum . map solveMachine $ machines
