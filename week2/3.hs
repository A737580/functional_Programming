

-- отсортировать список списков по длине, быстрой сортировкой






-- Быстрая сортировка списка списков по длине
quickSortByLength :: [[a]] -> [[a]]
quickSortByLength [] = []
quickSortByLength (x:xs) =
    let shorter = quickSortByLength [ys | ys <- xs, length ys < length x]
        longer = quickSortByLength [ys | ys <- xs, length ys >= length x]
    in shorter ++ [x] ++ longer

-- Альтернативная версия с использованием filter
quickSortByLength' :: [[a]] -> [[a]]
quickSortByLength' [] = []
quickSortByLength' (x:xs) =
    let shorter = quickSortByLength' (filter (\ys -> length ys < length x) xs)
        equalOrLonger = quickSortByLength' (filter (\ys -> length ys >= length x) xs)
    in shorter ++ [x] ++ equalOrLonger

-- Тестирование
main :: IO ()
main = do
    putStrLn "=== Быстрая сортировка списков по длине ==="
    
    let test1 = ["hello", "a", "world", "!", "quick", "sort"]
    putStrLn $ "Исходный список: " ++ show test1
    putStrLn $ "Отсортированный: " ++ show (quickSortByLength test1)
    putStrLn $ "Отсортированный (v2): " ++ show (quickSortByLength' test1)
    
    putStrLn "\n2. С пустыми списками:"
    let test2 = [[1,2,3], [], [1], [1,2], []]
    putStrLn $ "Исходный: " ++ show test2
    putStrLn $ "Отсортированный: " ++ show (quickSortByLength test2)
    
    putStrLn "\n3. Строки разной длины:"
    let test3 = ["я", "быстрая", "сортировка", "по", "длине", "!"]
    putStrLn $ "Исходный: " ++ show test3
    putStrLn $ "Отсортированный: " ++ show (quickSortByLength test3)
    
    putStrLn "\n4. Пустой список:"
    let test4 = [] :: [[Int]]
    putStrLn $ "Исходный: " ++ show test4
    putStrLn $ "Отсортированный: " ++ show (quickSortByLength test4)
    
    putStrLn "\n5. Один элемент:"
    let test5 = [["один"]]
    putStrLn $ "Исходный: " ++ show test5
    putStrLn $ "Отсортированный: " ++ show (quickSortByLength test5)




-- упрощенный вариант


-- quickSortByLength :: [[a]] -> [[a]]
-- quickSortByLength [] = []
-- quickSortByLength (x:xs) =
--     let
--         -- Фильтруем элементы короче x
--         shorterList = filterShorter xs x
--         -- Фильтруем элементы длиннее или равные x
--         longerList = filterLonger xs x
--         -- Рекурсивно сортируем оба подсписка
--         sortedShorter = quickSortByLength shorterList
--         sortedLonger = quickSortByLength longerList
--     in
--         sortedShorter ++ [x] ++ sortedLonger

-- -- Функция для фильтрации элементов короче опорного
-- filterShorter :: [[a]] -> [a] -> [[a]]
-- filterShorter [] _ = []
-- filterShorter (y:ys) x
--     | length y < length x = y : filterShorter ys x
--     | otherwise = filterShorter ys x

-- -- Функция для фильтрации элементов длиннее или равных опорному
-- filterLonger :: [[a]] -> [a] -> [[a]]
-- filterLonger [] _ = []
-- filterLonger (y:ys) x
--     | length y >= length x = y : filterLonger ys x
--     | otherwise = filterLonger ys x