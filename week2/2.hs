-- деревья на хаскеле

-- добавить в строку пробелы после каждой запятой, точки, точки с запятой и дваоеточия, если их нет. Убрать  из той же строки пробелы перед соответсвующими знаками препинания

-- Шаблон знаков препинания из условия
template :: String
template = ".,!?:;"

-- Функция для нормализации пробелов вокруг знаков препинания
normalizeSpaces :: String -> String
normalizeSpaces = addSpacesAfterPunctuation . removeSpacesBeforePunctuation
  where
    -- Убираем пробелы перед знаками препинания
    removeSpacesBeforePunctuation :: String -> String
    removeSpacesBeforePunctuation [] = []
    removeSpacesBeforePunctuation (x:y:xs)
        | y `elem` template && x == ' '
            = y : removeSpacesBeforePunctuation xs
        | otherwise
            = x : removeSpacesBeforePunctuation (y:xs)
    removeSpacesBeforePunctuation [x] = [x]
    
    -- Добавляем пробелы после знаков препинания (с проверкой на существующий пробел)
    addSpacesAfterPunctuation :: String -> String
    addSpacesAfterPunctuation [] = []
    addSpacesAfterPunctuation (x:y:xs)
        | x `elem` template && y /= ' '  -- Знак препинания и следующий символ НЕ пробел
            = x : ' ' : addSpacesAfterPunctuation (y:xs)
        | x `elem` template && y == ' '  -- Знак препинания и следующий символ пробел
            = x : y : addSpacesAfterPunctuation xs  -- Оставляем как есть
        | otherwise
            = x : addSpacesAfterPunctuation (y:xs)
    addSpacesAfterPunctuation [x] = [x]

-- Вспомогательная функция из условия (переворачивает порядок аргументов для ++)
(++++) :: [a] -> [a] -> [a]
(++++) a b = (++) b a

-- Тестирование
main :: IO ()
main = do
    putStrLn "=== Тестирование нормализации пробелов ==="
    putStrLn $ "Используемые знаки препинания: " ++ show template
    
    putStrLn "\n1. Обычный случай (без пробелов):"
    let test1 = "Привет,как дела?Хорошо!"
    putStrLn $ "Исходно:  \"" ++ test1 ++ "\""
    putStrLn $ "Результат: \"" ++ normalizeSpaces test1 ++ "\""
    
    putStrLn "\n2. Уже есть правильные пробелы:"
    let test2 = "Привет, как дела? Хорошо!"
    putStrLn $ "Исходно:  \"" ++ test2 ++ "\""
    putStrLn $ "Результат: \"" ++ normalizeSpaces test2 ++ "\""
    
    putStrLn "\n3. Пробелы перед знаками препинания:"
    let test3 = "Яблоки ,груши ; апельсины : бананы ."
    putStrLn $ "Исходно:  \"" ++ test3 ++ "\""
    putStrLn $ "Результат: \"" ++ normalizeSpaces test3 ++ "\""
    
    putStrLn "\n4. Сложный текст с разными знаками препинания:"
    let test4 = "Он сказал:«Привет»;я ответил:«Здравствуй».Мы поговорили,и разошлись!"
    putStrLn $ "Исходно:  \"" ++ test4 ++ "\""
    putStrLn $ "Результат: \"" ++ normalizeSpaces test4 ++ "\""
    
    putStrLn "\n5. Тест функции (++++):"
    putStrLn $ "[1,2] ++++ [3,4] = " ++ show ([1,2] ++++ [3,4])
    putStrLn $ "\"hello\" ++++ \" world\" = " ++ show ("hello" ++++ " world")
    
    putStrLn "\n6. Проверка всех знаков из template:"
    let test6 = "Точка.Запятая,Восклицание!Вопрос?Двоеточие:Точка с запятой;"
    putStrLn $ "Исходно:  \"" ++ test6 ++ "\""
    putStrLn $ "Результат: \"" ++ normalizeSpaces test6 ++ "\""



