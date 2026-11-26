-- day one
import System.IO


-- basic input
data Rotation = Rotation
  {direction :: Int
  , magnitude :: Int
  }

-- takes an input string and generates a input rotation from it
inputStrToTup :: String -> Rotation
inputStrToTup e = Rotation d m 
  where 
    -- get the direction and the magnitude
    d = lrToAp (head e)
    m = read   (drop 1 e) 
    -- take in a direction and returns antipodal 
    lrToAp :: Char -> Int
    lrToAp c =
      case c of
        'L' -> -1
        'R' ->  1
        _   ->  error ("Invalid direction: " ++ show c)

-- take in a dial starting position, an input rotation, and outputs the final position
newPos :: Int -> Rotation -> Int
newPos posIn r = posOut
  where 
    posOut = (((m * d + posIn) + 100) `mod` 100)
    d = direction r
    m = magnitude r


-- parses an input string and returns of list of dial positions at time t = n
parseInputs :: Int -> [String] -> [Int]
parseInputs posInit inputs = scanl newPos posInit rots
  where
    -- convert the list of strings to list of input rotations
    rots = map inputStrToTup inputs


-- read in the file and then compute the answer
main :: IO ()
main = do

  -- get the data from the input sequence in a file
  handle <- openFile "inputSequence.txt" ReadMode
  contents <- hGetContents handle

  -- takes this input sequence and returns the dial position after each accumulating input
  let dialPositions = parseInputs startingPosition $ lines contents

  -- print the answer
  putStrLn $ "\nAnswer: " ++ (show (countZeros dialPositions))
  putStrLn   "\nDONE!\n"

  where
    -- make a counter that keeps track of how many times we were at 0
    countZeros = length .filter (\x -> x == 0)
    startingPosition = 50 -- as per the prompt 