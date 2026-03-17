import Data.Char (toLower)
import Data.List (delete)

-- 1. Remove common characters between two names
removeCommon :: String -> String -> (String, String)
removeCommon [] s2 = ([], s2)
removeCommon (x:xs) s2
    | x `elem` s2 = removeCommon xs (delete x s2)
    | otherwise   = let (r1, r2) = removeCommon xs s2 in (x:r1, r2)

-- 2. Recursive FLAMES logic (The circular elimination)
calculateResult :: Int -> [String] -> String
calculateResult _ [final] = final
calculateResult count list = calculateResult count nextList
  where
    -- Find index to remove (1-based count translated to 0-based index)
    indexToRemove = (count - 1) `mod` length list
    -- Rotate the list so counting starts from the next item
    (before, _:after) = splitAt indexToRemove list
    nextList = after ++ before

-- 3. Main Logic
playFlames :: String -> String -> String
playFlames name1 name2 = 
    let 
        -- Clean names (lowercase and no spaces)
        n1 = filter (/= ' ') $ map toLower name1
        n2 = filter (/= ' ') $ map toLower name2
        -- Get remaining characters
        (left1, left2) = removeCommon n1 n2
        totalCount = length left1 + length left2
        -- Teacher-friendly categories
        categories = ["Listener", "Enthusiast", "Academic Peer", "Researcher", "Novice", "Scholar"]
    in 
        if totalCount == 0 
        then "Unique Bond" 
        else calculateResult totalCount categories

-- 4. IO Wrapper
main :: IO ()
main = do
    putStrLn "--- Welcome to the Classroom L.E.A.R.N.S. Predictor ---"
    putStr "Enter Teacher's Name: "
    teacher <- getLine
    putStr "Enter Student's Name: "
    student <- getLine
    
    let result = playFlames teacher student
    putStrLn $ "\nThe predicted dynamic is: " ++ result