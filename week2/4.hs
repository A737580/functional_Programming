
-- работа со списками
-- объявление дерева

-- main::  IO ()
-- main = do
--     putStrLn $ show $ len_tree Empty
--     putStrLn $ show $ len_tree (Branch 8 Empty (Branch 12 Empty Empty))



-- data Tree a = Empty | Branch  a (Tree a) (Tree a)

-- len_tree :: (Tree a) -> Int
-- len_tree Empty = 0
-- len_tree (Branch _ l r) = len_tree l + len_tree r + 1

-- tr = Branch 8 Empty (Branch 12 Empty Empty)


-- ghci> :l lab1_1.hs
-- ghci> do(main)


-- Пример работы
-- main::  IO ()
-- main = do
--     putStrLn $ show $ len_tree Empty
--     putStrLn $ show $ len_tree tr



-- data Tree a = Empty 
--             | Branch  a (Tree a) (Tree a) 
--             deriving Show

-- len_tree :: (Tree a) -> Int
-- len_tree Empty = 0
-- len_tree (Branch _ l r) = len_tree l + len_tree r + 1

-- tr = Branch 8 Empty (Branch 12 Empty Empty)










--Вычислить сумму всех элементов дерева которые не входят в заданный диапозон



-- Рекурсивный алгоритм

-- sumOutsideRange Empty _ _ = 0  -- Базовый случай: пустое дерево
-- sumOutsideRange (Node left value right) minVal maxVal
--     | value < minVal = value + leftSum + rightSum  -- Значение меньше диапазона
--     | value > maxVal = value + leftSum + rightSum  -- Значение больше диапазона  
--     | otherwise      = leftSum + rightSum          -- Значение в диапазоне
--   where
--     leftSum  = sumOutsideRange left minVal maxVal   -- Рекурсия в левое поддерево
--     rightSum = sumOutsideRange right minVal maxVal  -- Рекурсия в правое поддерево



-- Определение бинарного дерева
data Tree a = Empty | Node (Tree a) a (Tree a) deriving (Show)

-- Функция для вычисления суммы элементов, не входящих в диапазон [minVal, maxVal]
sumOutsideRange :: (Ord a, Num a) => Tree a -> a -> a -> a
sumOutsideRange Empty _ _ = 0
sumOutsideRange (Node left value right) minVal maxVal
    | value < minVal = value + leftSum + rightSum
    | value > maxVal = value + leftSum + rightSum
    | otherwise      = leftSum + rightSum
  where
    leftSum  = sumOutsideRange left minVal maxVal
    rightSum = sumOutsideRange right minVal maxVal

-- Альтернативная версия с использованием обхода в глубину
sumOutsideRange' :: (Ord a, Num a) => Tree a -> a -> a -> a
sumOutsideRange' tree minVal maxVal = sum [x | x <- toList tree, x < minVal || x > maxVal]
  where
    toList Empty = []
    toList (Node left val right) = toList left ++ [val] ++ toList right

-- Создание тестового дерева
testTree :: Tree Int
testTree = 
    Node 
        (Node 
            (Node Empty 1 Empty)
            5
            (Node Empty 8 Empty)
        )
        10
        (Node 
            (Node Empty 15 Empty)
            20
            (Node Empty 25 Empty)
        )
-- Дерево: 
--       10
--      /  \
--     5    20
--    / \   / \
--   1   8 15  25

-- Тестирование
main :: IO ()
main = do
    putStrLn "=== Сумма элементов вне диапазона ==="
    
    putStrLn $ "Тестовое дерево: " ++ show testTree
    
    putStrLn "\n1. Диапазон [5, 20]:"
    putStrLn $ "Элементы вне диапазона: 1, 25"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange testTree 5 20) ++ " (ожидается: 26)"
    
    putStrLn "\n2. Диапазон [1, 25] (все элементы):"
    putStrLn $ "Элементы вне диапазона: нет"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange testTree 1 25) ++ " (ожидается: 0)"
    
    putStrLn "\n3. Диапазон [10, 15]:"
    putStrLn $ "Элементы вне диапазона: 1, 5, 8, 20, 25"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange testTree 10 15) ++ " (ожидается: 59)"
    
    putStrLn "\n4. Диапазон [100, 200] (все элементы меньше):"
    putStrLn $ "Элементы вне диапазона: все (1,5,8,10,15,20,25)"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange testTree 100 200) ++ " (ожидается: 84)"
    
    putStrLn "\n5. Диапазон [0, 0] (все элементы больше):"
    putStrLn $ "Элементы вне диапазона: все"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange testTree 0 0) ++ " (ожидается: 84)"
    
    putStrLn "\n6. Пустое дерево:"
    putStrLn $ "Сумма: " ++ show (sumOutsideRange Empty 0 100) ++ " (ожидается: 0)"
    
    putStrLn "\n7. Сравнение двух версий:"
    putStrLn $ "Версия 1: " ++ show (sumOutsideRange testTree 8 15)
    putStrLn $ "Версия 2: " ++ show (sumOutsideRange' testTree 8 15)
