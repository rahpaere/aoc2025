import Data.List
import Data.Ord

import Data.Map (Map)
import qualified Data.Map as Map

toAll :: [String] -> [(String, [String])]
toAll [] = []
toAll (header:dests) = [(source, dests)]
    where source = init header

nextFlow' :: Map String [String] -> (String, Int) -> [(String, Int)]
nextFlow' machines (source, n) = [(dest, n) | dest <- dests]
    where dests = Map.findWithDefault [] source machines

addFlows :: (String, Int) -> (String, Int) -> (String, Int)
addFlows (_, a) (k, b) = (k, a + b)

sameFlow :: (String, Int) -> (String, Int) -> Bool
sameFlow a b = fst a == fst b

combineFlows :: [(String, Int)] -> [(String, Int)]
combineFlows flows = map (foldl addFlows ("", 0)) groups
    where groups = groupBy sameFlow . sort $ flows

nextFlow :: Map String [String] -> [(String, Int)] -> [(String, Int)]
nextFlow machines cur = combineFlows . concatMap (nextFlow' machines) $ cur

readMachines :: String -> Map String [String]
readMachines = Map.insert "out" ["out"] . Map.fromList . concatMap (toAll . words) . lines

runMachines :: Map String [String] -> Int
runMachines machines = runMachines' [("you", 1)]
    where
        runMachines' [("out", n)] = n
        runMachines' flows = runMachines' $ nextFlow machines flows

main :: IO ()
main = do
    machines <- readMachines <$> getContents
    print . runMachines $ machines
