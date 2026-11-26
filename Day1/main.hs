-- day one
import System.IO
import Language.Haskell.TH (conE)

-- Input sequence to unlock the door
testSeq = ["L68", "L30", "R48", "L5", "R60", "L55", "L1", "L99", "R14", "L82"]
testSeqSimple = ["R3", "R5", "L6", "R20", "L23", "R1", "R5", "L5", "L3", "R3"] -- should end at 99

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
    d = lrToAp (take 1 e)
    m = read (drop 1 e) 
    -- take in a direction and returns antipodal 
    lrToAp s
      | s == "L"  = -1 
      | otherwise =  1-- assumes clean data


-- take in a dial starting position, an input rotation, and outputs the final position
newPos :: Int -> Rotation -> Int
newPos posIn r = posOut
  where 
    posOut = (((m * d + posIn) + 100) `rem` 100)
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