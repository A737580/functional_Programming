
data Tree = Empty
          | Node (Int, Int) Tree Tree
          deriving Show

divBy3 :: Int -> Bool
divBy3 x = mod x 3 == 0

sumTree :: Tree -> Int
sumTree Empty = 0
sumTree (Node (a, b) left right) =
    let current =
            if divBy3 a
            then b
            else 0
        leftSum  = sumTree left
        rightSum = sumTree right
    in current + leftSum + rightSum

exampleTree :: Tree
exampleTree =
    Node (3, 10)
        (Node (4, 5) Empty Empty)
        (Node (6, 7) Empty Empty)


-- exampleTree =
--     Node (3, 10)
--         (Node (4, 5)
--             (Node (1, 2) Empty Empty)
--             (Node (7, 8) Empty Empty)
--         )
--         (Node (6, 7)
--             (Node (9, 10)
--                 (Node (11, 12) Empty Empty)
--                 (Node (13, 14) Empty Empty)
--             )
--             (Node (15, 16)
--                 (Node (17, 18) Empty Empty)
--                 (Node (19, 20) Empty Empty)
--             )
--         )



main :: IO ()
main = do
    let result = sumTree exampleTree
    putStrLn "Сумма значений:"
    print result
