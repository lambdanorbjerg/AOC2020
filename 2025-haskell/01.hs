data Dir = L Integer | R Integer

type State = Integer

rotate :: State -> Dir -> (State, Integer) 
rotate state (L x) = ((state - x) `rem` 100 , 0)
rotate state (R x) = ((state + x) `rem` 100 ,  0)

parse :: String -> Dir
parse ('L': x) = L (read x :: Integer)
parse ('R': x) = R (read x :: Integer)


main :: IO ()
main = do 
    line <- readLn
    putStrLn line