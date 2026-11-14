import Data.List

parseCoords :: String -> (Int, Int)
parseCoords s = read $ concat ["(", s, ")"]

main :: IO ()
main = do
    points <- map parseCoords <$> lines <$> getContents
    let minX = minimum $ map fst points
        minY = minimum $ map snd points
        width = (maximum $ map fst points) - minX
        height = (maximum $ map snd points) - minY
    putStrLn $ "<svg viewBox=\"" ++ show minX ++ " " ++ show minY ++ " " ++ show width ++ " " ++ show height ++ "\" xmlns=\"http://www.w3.org/2000/svg\">"
    putStrLn $ "<path d=\"M" ++ concat [" " ++ show x ++ " " ++ show y | (x, y) <- points] ++ " Z\" stroke=\"black\" fill=\"gray\" />"
    putStrLn "</svg>"
