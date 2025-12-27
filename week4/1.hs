-- обход троичного дерева. в качестве элемента это кортеж или трех элементов разных типов (пример, целое, флоат, стринг)
-- создаем экземпляр класса для поиска глубины, пути, колличества элеметов

-- проверка на наличие элемента , высота, путь к элементу.
-- обход(любой),


-- Троичное дерево с кортежами (Int, Float, String)
module HeteroTernaryTree where

data TupleTree = EmptyTT 
               | NodeTT (Int, Float, String) TupleTree TupleTree TupleTree
               deriving (Show, Eq)

-- Создание примера дерева
exampleTree :: TupleTree
exampleTree =
    NodeTT (1, 1.0, "CEO")
        (NodeTT (2, 2.1, "CTO")
            (NodeTT (4, 4.1, "Backend Lead") EmptyTT EmptyTT EmptyTT)
            (NodeTT (5, 5.1, "Frontend Lead") EmptyTT EmptyTT EmptyTT)
            (NodeTT (6, 6.1, "DevOps Lead") EmptyTT EmptyTT EmptyTT))
        (NodeTT (3, 3.1, "CFO")
            (NodeTT (7, 7.1, "Accounting") EmptyTT EmptyTT EmptyTT)
            EmptyTT
            (NodeTT (8, 8.1, "Finances") EmptyTT EmptyTT EmptyTT))
        (NodeTT (9, 9.1, "COO") EmptyTT EmptyTT EmptyTT)

-- Pre-order обход
preOrder :: TupleTree -> [(Int, Float, String)]
preOrder EmptyTT = []
preOrder (NodeTT value left middle right) =
    value : preOrder left ++ preOrder middle ++ preOrder right

-- Post-order обход
postOrder :: TupleTree -> [(Int, Float, String)]
postOrder EmptyTT = []
postOrder (NodeTT value left middle right) =
    postOrder left ++ postOrder middle ++ postOrder right ++ [value]

-- Обход с фильтрацией
filterByInt :: (Int -> Bool) -> TupleTree -> [(Int, Float, String)]
filterByInt predicate = filter (\(i, _, _) -> predicate i) . preOrder

filterByString :: (String -> Bool) -> TupleTree -> [(Int, Float, String)]
filterByString predicate = filter (\(_, _, s) -> predicate s) . preOrder

-- Поиск элемента
findNode :: (Int, Float, String) -> TupleTree -> Bool
findNode target = any (== target) . preOrder

-- Сумма Int компонент
sumInts :: TupleTree -> Int
sumInts = sum . map (\(i, _, _) -> i) . preOrder

-- Среднее Float компонент
avgFloats :: TupleTree -> Float
avgFloats tree = 
    let floats = map (\(_, f, _) -> f) (preOrder tree)
        n = fromIntegral (length floats) :: Float
    in if n > 0 then sum floats / n else 0.0

-- Объединение всех строк
concatStrings :: TupleTree -> String
concatStrings = concat . map (\(_, _, s) -> s ++ " ") . preOrder

-- Главная функция с демонстрацией
main :: IO ()
main = do
    putStrLn "Пример троичного дерева с кортежами (Int, Float, String):"
    print exampleTree
    
    putStrLn "\nPre-order обход:"
    mapM_ print $ preOrder exampleTree
    
    putStrLn "\nPost-order обход:"
    mapM_ print $ postOrder exampleTree
    
    putStrLn "\nТолько узлы с Int > 3:"
    mapM_ print $ filterByInt (> 3) exampleTree
    
    putStrLn "\nТолько узлы, содержащие 'Lead' в строке:"
    mapM_ print $ filterByString (contains "Lead") exampleTree
    
    putStrLn $ "\nСумма всех Int: " ++ show (sumInts exampleTree)
    putStrLn $ "Среднее всех Float: " ++ show (avgFloats exampleTree)
    putStrLn $ "Все строки: " ++ concatStrings exampleTree
    
    putStrLn $ "\nПоиск (2, 2.1, 'CTO'): " ++ 
               show (findNode (2, 2.1, "CTO") exampleTree)
    putStrLn $ "Поиск (99, 0.0, 'None'): " ++ 
               show (findNode (99, 0.0, "None") exampleTree)
  where
    contains substring str = substring `isInfixOf` str
    isInfixOf = any . (. tails) . (.) . (==) . (substring `isPrefixOf`)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails xs@(_:ys) = xs : tails ys