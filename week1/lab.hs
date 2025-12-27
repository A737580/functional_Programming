seriesA :: Double -> Int -> Double
seriesA x n = x ^ n

seriesB :: Int -> Int
seriesB n = sum [1..n]

seriesC :: Int -> Int
seriesC n = sum[1..sum[1..n]]

seriesD :: Double -> Int -> Double
seriesD x n = sum [x ^ (-i) | i <- [1..n]]


main = do
    putStrLn "\n--- Часть 1: ряды ---"

    -- Тестирование seriesA
    putStrLn "1a"
    putStrLn $ "x=2, n=3: " ++ show (seriesA 2 3)    -- 8.0
    putStrLn $ "x=3, n=4: " ++ show (seriesA 3 4)    -- 81.0
    
    -- Тестирование seriesB
    putStrLn "\n1b"
    putStrLn $ "x=2, n=3: " ++ show (seriesB 2 3)    -- 0.5 + 0.25 + 0.125 = 0.875
    putStrLn $ "x=4, n=2: " ++ show (seriesB 4 2)    -- 0.25 + 0.0625 = 0.3125

    -- Тестирование seriesB
    putStrLn "\n1b"
    putStrLn $ "x=2, n=3: " ++ show (seriesC 2 3)    -- 0.5 + 0.25 + 0.125 = 0.875
    putStrLn $ "x=4, n=2: " ++ show (seriesC 4 2)    -- 0.25 + 0.0625 = 0.3125

    -- Тестирование seriesD
    putStrLn "\n1d"
    putStrLn $ "x=2, n=3: " ++ show (seriesD 2 3)    -- 0.5 + 0.25 + 0.125 = 0.875
    putStrLn $ "x=4, n=2: " ++ show (seriesD 4 2)    -- 0.25 + 0.0625 = 0.3125




















seriesE :: Int -> Int
seriesE n = n * factorial n
  where
    factorial 0 = 1
    factorial k = k * factorial (k-1)

-- 1f. a_n = sum_{i=1}^n i!
seriesF :: Int -> Int
seriesF n = sum [factorial i | i <- [1..n]]
  where
    factorial 0 = 1
    factorial k = k * factorial (k-1)

-- ==================== ЧАСТЬ 2: ФУНКЦИИ ДЛЯ РАБОТЫ СО СПИСКАМИ ====================

-- 2a. GetN - функция вычленения N-ого элемента из заданного списка
getN :: Int -> [a] -> Maybe a
getN n lst
    | n < 0 = Nothing
    | n >= length lst = Nothing
    | otherwise = Just (lst !! n)

-- 2b. ListSum - функция сложения элементов двух списков
listSum :: Num a => [a] -> [a] -> [a]
listSum [] ys = ys
listSum xs [] = xs
listSum (x:xs) (y:ys) = (x + y) : listSum xs ys

-- 2c. OddEven - функция перестановки местами соседних чётных и нечётных участков
oddEven :: [a] -> [a]
oddEven [] = []
oddEven [x] = [x]
oddEven (x:y:xs) = y : x : oddEven xs

-- ==================== ТЕСТИРОВАНИЕ ====================

main :: IO ()
main = do
    putStrLn "=== ЛАБОРАТОРНАЯ РАБОТА 1 ==="
    
    putStrLn "\n--- Часть 1: Степенные ряды ---"
    
    -- Тестирование seriesA: a_n = x^n
    putStrLn "1a. a_n = x^n:"
    putStrLn $ "x=2, n=3: " ++ show (seriesA 2 3)    -- 8.0
    putStrLn $ "x=3, n=4: " ++ show (seriesA 3 4)    -- 81.0
    
    -- Тестирование seriesD: a_n = sum x^{-i}
    putStrLn "\n1d. a_n = sum_{i=1}^n x^{-i}:"
    putStrLn $ "x=2, n=3: " ++ show (seriesD 2 3)    -- 0.5 + 0.25 + 0.125 = 0.875
    putStrLn $ "x=4, n=2: " ++ show (seriesD 4 2)    -- 0.25 + 0.0625 = 0.3125
    
    -- Тестирование seriesE: a_n = sum n!
    putStrLn "\n1e. a_n = sum_{i=1}^n n!:"
    putStrLn $ "n=3: " ++ show (seriesE 3)    -- 3 * 3! = 18
    putStrLn $ "n=4: " ++ show (seriesE 4)    -- 4 * 4! = 96
    
    -- Тестирование seriesF: a_n = sum i!
    putStrLn "\n1f. a_n = sum_{i=1}^n i!:"
    putStrLn $ "n=3: " ++ show (seriesF 3)    -- 1! + 2! + 3! = 1 + 2 + 6 = 9
    putStrLn $ "n=4: " ++ show (seriesF 4)    -- 1 + 2 + 6 + 24 = 33
    
    putStrLn "\n--- Часть 2: Функции для работы со списками ---"
    
    -- Тестирование getN
    let testList = [10, 20, 30, 40, 50]
    putStrLn "2a. GetN - извлечение N-го элемента:"
    putStrLn $ "Список: " ++ show testList
    putStrLn $ "getN 2: " ++ show (getN 2 testList)    -- Just 30
    putStrLn $ "getN 5: " ++ show (getN 5 testList)    -- Nothing
    putStrLn $ "getN (-1): " ++ show (getN (-1) testList) -- Nothing
    
    -- Тестирование listSum
    let list1 = [1, 2, 3, 4]
    let list2 = [10, 20, 30]
    putStrLn "\n2b. ListSum - сложение элементов двух списков:"
    putStrLn $ "Список 1: " ++ show list1
    putStrLn $ "Список 2: " ++ show list2
    putStrLn $ "Результат: " ++ show (listSum list1 list2) -- [11, 22, 33, 4]
    
    -- Тестирование oddEven
    let testList2 = [1, 2, 3, 4, 5, 6]
    putStrLn "\n2c. OddEven - перестановка чётных и нечётных элементов:"
    putStrLn $ "Исходный список: " ++ show testList2
    putStrLn $ "Результат: " ++ show (oddEven testList2) -- [2, 1, 4, 3, 6, 5]
    
    putStrLn "\n=== ТЕСТИРОВАНИЕ ЗАВЕРШЕНО ==="

-- Дополнительная функция для демонстрации работы с вводом
interactiveDemo :: IO ()
interactiveDemo = do
    putStrLn "\n--- ИНТЕРАКТИВНАЯ ДЕМОНСТРАЦИЯ ---"
    
    putStr "Введите x для ряда 1a (x^n): "
    inputX <- getLine
    let x = read inputX :: Double
    
    putStr "Введите n для ряда 1a: "
    inputN <- getLine
    let n = read inputN :: Int
    
    putStrLn $ "Результат seriesA: " ++ show (seriesA x n)
    
    putStr "Введите список чисел через пробел: "
    inputList <- getLine
    let lst = map read (words inputList) :: [Int]
    
    putStrLn $ "OddEven результат: " ++ show (oddEven lst)