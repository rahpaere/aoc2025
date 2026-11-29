import Data.List
import Data.Ord

import Data.Map (Map)
import qualified Data.Map as Map

data Flow = Flow {
    machine :: String,
    dacVisited :: Bool,
    fftVisited :: Bool,
    weight :: Int
} deriving (Eq, Ord, Show)

addFlows :: Flow -> Flow -> Flow
addFlows Flow{weight=w} b = b{weight=w + weight b}

sameFlow :: Flow -> Flow -> Bool
sameFlow
    Flow{machine=mA, dacVisited=dA, fftVisited=fA}
    Flow{machine=mB, dacVisited=dB, fftVisited=fB} =
        mA == mB && dA == dB && fA == fB

combineFlows :: [Flow] -> [Flow]
combineFlows flows = map (foldl addFlows (Flow "" False False 0)) groups
    where groups = groupBy sameFlow . sort $ flows

markVisits :: Flow -> Flow
markVisits flow@(Flow{machine=m, dacVisited=d, fftVisited=f}) =
    flow{dacVisited=d || m == "dac", fftVisited=f || m == "fft"}

nextFlow' :: Map String [String] -> Flow -> [Flow]
nextFlow' machines flow = [flow{machine=dest} | dest <- dests]
    where dests = Map.findWithDefault [] (machine flow) machines

nextFlow :: Map String [String] -> [Flow] -> [Flow]
nextFlow machines = combineFlows . concatMap (nextFlow' machines . markVisits)

runMachines :: Map String [String] -> Int
runMachines machines =
    case outcome of
        [w] -> w
        _ -> 0
    where
        run flows = if flows == flows' then flows' else run flows'
            where flows' = nextFlow machines flows
        target f = machine f == "out" && dacVisited f && fftVisited f
        outcome = map weight . filter target . run $ [Flow "svr" False False 1]

toAll :: [String] -> [(String, [String])]
toAll [] = []
toAll (header:dests) = [(source, dests)]
    where source = init header

readMachines :: String -> Map String [String]
readMachines = Map.insert "out" ["out"] . Map.fromList . concatMap (toAll . words) . lines

part2 :: String -> String
part2 = show . runMachines . readMachines

main :: IO ()
main = interact part2
