
-- написать список который формируется по двум другим спискам: каждые первые элементы сравниваются между собой и записываются в порядке убывания если разные, и один раз если одинаковые

-- Функция для объединения двух списков по заданному правилу
mergeLists :: Ord a => [a] -> [a] -> [a]
mergeLists [] ys = ys
mergeLists xs [] = xs
mergeLists (x:xs) (y:ys)
    | x > y     = x : mergeLists xs (y:ys)
    | x < y     = y : mergeLists (x:xs) ys
    | otherwise = x : mergeLists xs ys


-- Тестирование
main :: IO ()
main = do
    putStrLn "=== Тестирование объединения списков ==="
    
    putStrLn "\n1. Разные элементы:"
    putStr "mergeLists [5, 3, 1] [6, 4, 2] = "
    print $ mergeLists [5, 3, 1] [6, 4, 2]  -- [6,5,4,3,2,1]
    
    putStrLn "\n2. С одинаковыми элементами:"
    putStr "mergeLists [5, 3, 1] [5, 2, 1] = "
    print $ mergeLists [5, 3, 1] [5, 2, 1]  -- [5,3,2,1]
    
    putStrLn "\n3. Списки разной длины:"
    putStr "mergeLists [7, 4] [6, 3, 1] = "
    print $ mergeLists [7, 4] [6, 3, 1]     -- [7,6,4,3,1]
    
    putStrLn "\n4. Один пустой список:"
    putStr "mergeLists [3, 2, 1] [] = "
    print $ mergeLists [3, 2, 1] []         -- [3,2,1]
    putStr "mergeLists [] [4, 2, 1] = "
    print $ mergeLists [] [4, 2, 1]         -- [4,2,1]
    
    putStrLn "\n5. Строки (лексикографическое сравнение):"
    putStr "mergeLists [\"cat\", \"apple\"] [\"dog\", \"banana\"] = "
    print $ mergeLists ["cat", "apple"] ["dog", "banana"]  -- ["dog","cat","banana","apple"]















-- добавить в строку пробелы после каждой запятой, точки, точки с запятой и дваоеточия, если их нет. Убрать  из той же строки пробелы перед соответсвующими знаками препинания

(++++) a b = (++) b a
tamplate = ".,!?:;"

-- отсортировать список списков по длине, быстрой сортировкой
