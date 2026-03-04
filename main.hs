module Main where
import Data.Map.Strict (fromListWith, toList)
import qualified Data.Array as A
import Text.Printf (printf)



newtype Probability a 
  = Probability { getProbabilities :: [(a,Double)] }
    deriving Show

--Part 1
instance Functor Probability where
  fmap f (Probability xs) =
    Probability [(f x, p) | (x, p) <- xs]

instance Applicative Probability where
  pure x = Probability [(x, 1.0)]

  (Probability fs) <*> (Probability xs) =
    Probability
      [(f x, pf * px) | (f, pf) <- fs, (x, px) <- xs]

instance Monad Probability where
  (Probability xs) >>= f =
    Probability
      [(y, p * q) | (x, p) <- xs, (y, q) <- getProbabilities (f x) ]

--Part 2
--All possible dice rolls and their probabilities
roll :: Probability Int
roll = Probability [ (i,1/6) | i <- [1..6] ]

--Get all possible sums of two rolls (non-normalized)
twoRolls :: Probability Int
twoRolls = do
  a <- roll
  b <- roll
  pure $ a + b

--Normalize a probability distribution by summing all same-value probabilities
normalize :: (Ord a) => Probability a -> Probability a
normalize (Probability xs) =
  Probability (toList (fromListWith (+) xs))

--Part 3

rollDice :: Int -> Probability Int
rollDice n
  |n <= 0 = pure 0
  |otherwise = foldl addDie roll (replicate (n - 1) ())
  where
    --Function to add the new roll to the previous probability distribution.
    --Ensuring the distribution list doesn't expand exponentially.
    addDie prev _ = normalize $ do
      a <- prev
      b <- roll
      pure (a + b)

mode :: Probability a -> a
mode (Probability xs) = 
  fst (foldl1 (\(a, pa) (b, pb) -> if pb > pa then (b, pb) else (a, pa)) xs)

--Part 4

--rollingStones ! n is the probability distribution over the number of rolls
--needed to equal or exceed n stones.
rollingStones :: A.Array Int (Probability Int)
rollingStones = arr
  where
    arr = A.array (0, 50) [(n, compute n) | n <- [0..50]]
    compute 0 = Probability [(0, 1.0)]
    compute n = normalize $ Probability $ concatMap (rollFor n) [1..6]
    rollFor n d
      |d >= n = [(1, 1.0 / 6.0)]
      |otherwise = [(k + 1, p / 6.0) | (k, p) <- getProbabilities (arr A.! (n - d))]

--Probability that the first player wins an n-stone game
firstPlayerWins :: Int -> Double
firstPlayerWins n = sum [p | (k, p) <- getProbabilities (rollingStones A.! n), odd k]


main :: IO ()
main = do
  putStrLn "Distribution (1 roll)"
  print (roll)
  putStrLn "\nDistribution (2 rolls)"
  print (normalize twoRolls)
  putStrLn "\nMode of 100 dice rolls:"
  print (mode (rollDice 100))
  putStrLn "\nProbability that the first player wins an n-stone game of Rolling Stones:"
  mapM_ (\n -> printf "%d: %.2f%%\n" n (firstPlayerWins n * 100)) [2..50]

