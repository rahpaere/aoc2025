import Data.Ord
import Data.Bits
import Data.List
import Data.List.Split
import Control.Monad
import Debug.Trace

parseMachine :: String -> ([Int], [[Int]])
parseMachine s = (joltages, schematics)
    where
        parts = drop 1 . words $ s
        joltagePart = last parts
        schematicParts = init parts
        joltages = parseNums joltagePart
        schematics = map (take (length joltages) . indicators . parseNums) $ schematicParts

parseNums :: String -> [Int]
parseNums = map read . splitOn "," . init . drop 1

indicators :: [Int] -> [Int]
indicators xs = (intercalate [1] . map (flip replicate 0 . subtract 1) $ (zipWith subtract (-1:xs) xs)) ++ (1:repeat 0)

pushButton :: [Int] -> [Int] -> [Int]
pushButton = zipWith subtract

solveMachine :: [Int] -> [[Int]] -> [[[Int]]]
solveMachine joltages schematics
    | all (== 0) joltages = [[]]
    | any (< 0) joltages = []
    | schematics == [] = []
    | otherwise = 
        let (s:ss) = schematics
            takeB = map (s:) $ solveMachine (pushButton s joltages) schematics
            skipB = solveMachine joltages ss
        in takeB ++ skipB

main :: IO ()
main = do
    machines <- map parseMachine . lines <$> getContents
    print . sum $ map (minimum . map length . uncurry solveMachine) machines
