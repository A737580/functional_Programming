{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveTraversable #-}

module TernaryTreeWithTuples where

import Data.List (intercalate)
import qualified Data.Foldable as F

-- 1. Определение структуры троичного дерева с кортежами (Int, Float, String)
data TernaryTree a = Empty
                   | Node a (TernaryTree a) (TernaryTree a) (TernaryTree a)
                   deriving (Show, Eq, Functor, Foldable, Traversable)

-- Синоним для конкретного типа с кортежами
type TupleTree = TernaryTree (Int, Float, String)

-- 2. Вспомогательные функции для создания дерева
emptyTree :: TupleTree
emptyTree = Empty

singleton :: (Int, Float, String) -> TupleTree
singleton value = Node value Empty Empty Empty

-- Пример дерева для тестирования
exampleTree :: TupleTree
exampleTree =
    Node (1, 1.0, "root")
        (Node (2, 2.0, "left")
            (Node (4, 4.0, "left-left") Empty Empty Empty)
            (Node (5, 5.0, "left-middle") Empty Empty Empty)
            (Node (6, 6.0, "left-right") Empty Empty Empty))
        (Node (3, 3.0, "middle")
            (Node (7, 7.0, "middle-left") Empty Empty Empty)
            Empty
            (Node (8, 8.0, "middle-right") Empty Empty Empty))
        (Node (9, 9.0, "right") Empty Empty Empty)

-- 3. МЕТОДЫ ДЛЯ РАБОТЫ С ДЕРЕВОМ

-- 3.1. Проверка наличия элемента (по всем трем компонентам кортежа)
contains :: (Eq a) => a -> TernaryTree a -> Bool
contains _ Empty = False
contains target (Node value left middle right) =
    value == target || contains target left 
                    || contains target middle 
                    || contains target right

-- Проверка по отдельным компонентам
containsInt :: Int -> TupleTree -> Bool
containsInt n = any (\(i, _, _) -> i == n)

containsFloat :: Float -> TupleTree -> Bool
containsFloat f = any (\(_, fl, _) -> fl == f)

containsString :: String -> TupleTree -> Bool
containsString s = any (\(_, _, st) -> st == s)

-- 3.2. Высота дерева
height :: TernaryTree a -> Int
height Empty = 0
height (Node _ left middle right) =
    1 + maximum [height left, height middle, height right]

-- 3.3. Путь к элементу (список направлений от корня)
type Path = [String]  -- "L", "M", "R" для левого, среднего, правого поддерева

findPath :: (Eq a) => a -> TernaryTree a -> Maybe Path
findPath target = findPathHelper []
  where
    findPathHelper _ Empty = Nothing
    findPathHelper path (Node value left middle right)
        | value == target = Just (reverse path)
        | otherwise = 
            case findPathHelper ("L":path) left of
                Just p -> Just p
                Nothing -> case findPathHelper ("M":path) middle of
                    Just p -> Just p
                    Nothing -> findPathHelper ("R":path) right

-- Версия с красивым выводом пути
pathToString :: Path -> String
pathToString [] = "корень"
pathToString path = intercalate " → " ("корень" : map dirToString path)
  where
    dirToString "L" = "левый"
    dirToString "M" = "средний"
    dirToString "R" = "правый"
    dirToString x = x

-- 3.4. Различные обходы дерева

-- Pre-order обход (корень → левое → среднее → правое)
preOrder :: TernaryTree a -> [a]
preOrder Empty = []
preOrder (Node value left middle right) =
    value : preOrder left ++ preOrder middle ++ preOrder right

-- Post-order обход (левое → среднее → правое → корень)
postOrder :: TernaryTree a -> [a]
postOrder Empty = []
postOrder (Node value left middle right) =
    postOrder left ++ postOrder middle ++ postOrder right ++ [value]

-- In-order обход (левое → корень → среднее → правое)
inOrder :: TernaryTree a -> [a]
inOrder Empty = []
inOrder (Node value left middle right) =
    inOrder left ++ [value] ++ inOrder middle ++ inOrder right

-- Level-order обход (по уровням)
levelOrder :: TernaryTree a -> [a]
levelOrder tree = concatMap snd $ levels tree 0
  where
    levels Empty _ = []
    levels (Node value left middle right) depth =
        (depth, [value]) : merge (levels left (depth + 1)) 
                                (merge (levels middle (depth + 1)) 
                                       (levels right (depth + 1)))
    
    merge [] ys = ys
    merge xs [] = xs
    merge ((d1, xs1):xs') ((d2, xs2):ys')
        | d1 == d2 = (d1, xs1 ++ xs2) : merge xs' ys'
        | d1 < d2  = (d1, xs1) : merge xs' ((d2, xs2):ys')
        | otherwise = (d2, xs2) : merge ((d1, xs1):xs') ys'

-- 3.5. Дополнительные полезные методы

-- Количество элементов
size :: TernaryTree a -> Int
size Empty = 0
size (Node _ left middle right) =
    1 + size left + size middle + size right

-- Получить элемент по пути
getByPath :: Path -> TernaryTree a -> Maybe a
getByPath [] (Node value _ _ _) = Just value
getByPath _ Empty = Nothing
getByPath ("L":rest) (Node _ left _ _) = getByPath rest left
getByPath ("M":rest) (Node _ _ middle _) = getByPath rest middle
getByPath ("R":rest) (Node _ _ _ right) = getByPath rest right
getByPath _ _ = Nothing

-- Поиск всех элементов, удовлетворяющих условию
findAll :: (a -> Bool) -> TernaryTree a -> [a]
findAll _ Empty = []
findAll predicate (Node value left middle right)
    | predicate value = value : rest
    | otherwise = rest
  where
    rest = findAll predicate left ++ findAll predicate middle ++ findAll predicate right

-- Преобразование дерева в строку (визуализация)
treeToString :: (Show a) => TernaryTree a -> String
treeToString = unlines . treeToStringHelper 0
  where
    treeToStringHelper _ Empty = []
    treeToStringHelper depth (Node value left middle right) =
        (replicate (depth * 4) ' ' ++ show value) :
        treeToStringHelper (depth + 1) left ++
        treeToStringHelper (depth + 1) middle ++
        treeToStringHelper (depth + 1) right

-- 4. КЛАСС ДЛЯ РАБОТЫ С ДЕРЕВОМ

class TreeOps t where
    type Element t :: *
    
    -- Основные операции
    treeContains :: Element t -> t -> Bool
    treeHeight :: t -> Int
    treePath :: Element t -> t -> Maybe Path
    treeTraverse :: t -> [Element t]
    
    -- Дополнительные
    treeSize :: t -> Int
    treeFindAll :: (Element t -> Bool) -> t -> [Element t]

-- Экземпляр для TernaryTree
instance TreeOps (TernaryTree a) where
    type Element (TernaryTree a) = a
    
    treeContains = contains
    treeHeight = height
    treePath = findPath
    treeTraverse = preOrder  -- по умолчанию pre-order
    treeSize = size
    treeFindAll = findAll

-- 5. ТЕСТИРОВАНИЕ И ДЕМОНСТРАЦИЯ

main :: IO ()
main = do
    putStrLn "=== Тестирование троичного дерева с кортежами ==="
    putStrLn ""
    
    putStrLn "1. Пример дерева:"
    putStrLn $ treeToString exampleTree
    
    putStrLn "2. Проверка наличия элементов:"
    putStrLn $ "Содержит (2, 2.0, \"left\")? " ++ show (contains (2, 2.0, "left") exampleTree)
    putStrLn $ "Содержит (10, 0.0, \"test\")? " ++ show (contains (10, 0.0, "test") exampleTree)
    putStrLn $ "Содержит Int=7? " ++ show (containsInt 7 exampleTree)
    putStrLn $ "Содержит String=\"root\"? " ++ show (containsString "root" exampleTree)
    
    putStrLn "\n3. Высота дерева:"
    putStrLn $ "Высота = " ++ show (height exampleTree)
    
    putStrLn "\n4. Пути к элементам:"
    let target1 = (4, 4.0, "left-left")
    case findPath target1 exampleTree of
        Just path -> putStrLn $ "Путь к " ++ show target1 ++ ": " ++ pathToString path
        Nothing -> putStrLn "Элемент не найден"
    
    let target2 = (8, 8.0, "middle-right")
    case findPath target2 exampleTree of
        Just path -> putStrLn $ "Путь к " ++ show target2 ++ ": " ++ pathToString path
        Nothing -> putStrLn "Элемент не найден"
    
    putStrLn "\n5. Различные обходы дерева:"
    
    putStrLn "Pre-order обход:"
    mapM_ (putStrLn . ("  " ++) . show) $ preOrder exampleTree
    
    putStrLn "\nIn-order обход:"
    mapM_ (putStrLn . ("  " ++) . show) $ inOrder exampleTree
    
    putStrLn "\nPost-order обход:"
    mapM_ (putStrLn . ("  " ++) . show) $ postOrder exampleTree
    
    putStrLn "\nLevel-order обход (по уровням):"
    mapM_ (putStrLn . ("  " ++) . show) $ levelOrder exampleTree
    
    putStrLn "\n6. Дополнительная информация:"
    putStrLn $ "Размер дерева (количество элементов): " ++ show (size exampleTree)
    
    putStrLn "\n7. Поиск всех элементов с Int > 5:"
    let found = findAll (\(i, _, _) -> i > 5) exampleTree
    mapM_ (putStrLn . ("  " ++) . show) found
    
    putStrLn "\n8. Получение элемента по пути [\"L\", \"M\"]:"
    case getByPath ["L", "M"] exampleTree of
        Just elem -> putStrLn $ "Элемент: " ++ show elem
        Nothing -> putStrLn "Элемент не найден"

-- 6. ПРИМЕР ИСПОЛЬЗОВАНИЯ КЛАССА TreeOps

demoTreeOps :: IO ()
demoTreeOps = do
    putStrLn "\n=== Демонстрация использования класса TreeOps ==="
    
    putStrLn $ "treeContains (3, 3.0, \"middle\") = " ++ 
               show (treeContains (3, 3.0, "middle") exampleTree)
    
    putStrLn $ "treeHeight = " ++ show (treeHeight exampleTree)
    
    putStrLn $ "treeSize = " ++ show (treeSize exampleTree)
    
    putStrLn "treeTraverse (pre-order):"
    mapM_ (putStrLn . ("  " ++) . show) $ take 3 $ treeTraverse exampleTree
    
    putStrLn "\nПоиск всех строк, содержащих 'left':"
    let leftElems = treeFindAll (\(_, _, s) -> "left" `isInfixOf` s) exampleTree
    mapM_ print leftElems
  where
    isInfixOf sub str = any (sub `isPrefixOf`) (tails str)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x:xs) (y:ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails xs@(_:ys) = xs : tails ys

-- 7. УТИЛИТЫ ДЛЯ РАБОТЫ С ДЕРЕВОМ

-- Создание сбалансированного дерева из списка
fromList :: [a] -> TernaryTree a
fromList [] = Empty
fromList (x:xs) = 
    let (left, rest1) = splitAt ((length xs + 2) `div` 3) xs
        (middle, right) = splitAt ((length rest1 + 1) `div` 2) rest1
    in Node x (fromList left) (fromList middle) (fromList right)

-- Пример использования fromList с кортежами
exampleFromList :: TupleTree
exampleFromList = fromList [
    (1, 1.0, "a"), (2, 2.0, "b"), (3, 3.0, "c"),
    (4, 4.0, "d"), (5, 5.0, "e"), (6, 6.0, "f"),
    (7, 7.0, "g"), (8, 8.0, "h"), (9, 9.0, "i")
    ]

-- Проверка симметрии
isSymmetric :: TernaryTree a -> Bool
isSymmetric tree = isMirror tree tree
  where
    isMirror Empty Empty = True
    isMirror (Node _ a b c) (Node _ x y z) = 
        isMirror a x && isMirror b y && isMirror c z
    isMirror _ _ = False

-- Глубокое сравнение
deepContains :: (a -> Bool) -> TernaryTree a -> Bool
deepContains predicate = any predicate . preOrder