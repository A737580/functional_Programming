{-# LANGUAGE FlexibleInstances #-}

-- реализация через класс общий для этих деревьев. Деревья элементы в узлах, элементы в листьях, справочник(слева больший элемент, справа меньше)
-- проверка на наличие элемента , высота, путь к элементу.
-- обход(любой), 

-- в задании требуется реализовать три разных типа деревьев, и для всех трёх определить общий интерфейс через типовой класс — то есть единый набор операций, одинаково работающий с разными структурами

class TreeLike t where
  emptyTree :: t a
  contains :: Ord a => a -> t a -> Bool
  height :: t a -> Int
  pathTo :: Ord a => a -> t a -> Maybe [a]
  traverseTree :: t a -> [a]

-- BST: элементы в узлах
data BST a = BSTEmpty | BSTNode a (BST a) (BST a)
  deriving (Show, Eq)

insertBST :: Ord a => a -> BST a -> BST a
insertBST x BSTEmpty = BSTNode x BSTEmpty BSTEmpty
insertBST x (BSTNode y l r)
  | x < y     = BSTNode y (insertBST x l) r
  | x > y     = BSTNode y l (insertBST x r)
  | otherwise = BSTNode y l r

instance TreeLike BST where
  emptyTree = BSTEmpty
  contains _ BSTEmpty = False
  contains x (BSTNode y l r)
    | x == y = True
    | x < y  = contains x l
    | otherwise = contains x r
  height BSTEmpty = 0
  height (BSTNode _ l r) = 1 + max (height l) (height r)
  pathTo _ BSTEmpty = Nothing
  pathTo x (BSTNode y l r)
    | x == y = Just [y]
    | x < y  = (y :) <$> pathTo x l
    | otherwise = (y :) <$> pathTo x r
  traverseTree BSTEmpty = []
  traverseTree (BSTNode x l r) = traverseTree l ++ [x] ++ traverseTree r

-- LeafTree: элементы в листьях
data LeafTree a = LEmpty | Leaf a | Branch (LeafTree a) (LeafTree a)
  deriving (Show, Eq)

instance TreeLike LeafTree where
  emptyTree = LEmpty
  contains _ LEmpty = False
  contains x (Leaf y) = x == y
  contains x (Branch l r) = contains x l || contains x r
  height LEmpty = 0
  height (Leaf _) = 1
  height (Branch l r) = 1 + max (height l) (height r)
  pathTo x t = if contains x t then Just [x] else Nothing  -- упрощённо
  traverseTree LEmpty = []
  traverseTree (Leaf x) = [x]
  traverseTree (Branch l r) = traverseTree l ++ traverseTree r

-- DictTree: справочник (обёртка)
newtype DictTree a = DictTree (BST a) deriving (Show, Eq)

instance TreeLike DictTree where
  emptyTree = DictTree BSTEmpty
  contains x (DictTree t) = contains x t
  height (DictTree t) = height t
  pathTo x (DictTree t) = pathTo x t
  traverseTree (DictTree t) = traverseTree t

-- Пример main
main :: IO ()
main = do
  let bst = foldl (flip insertBST) emptyTree [5,3,7,1,4]
      lt = Branch (Leaf 3) (Leaf 5)
      dict = foldl (flip insertDict) emptyTree [10,5,15]

  print $ contains 4 bst        -- True
  print $ pathTo 4 bst          -- Just [5,3,4]
  print $ height bst            -- 3
  print $ traverseTree bst      -- [1,3,4,5,7]

  print $ contains 5 lt         -- True
  print $ pathTo 5 lt           -- Just [5]
  print $ height lt             -- 2
  print $ traverseTree lt       -- [3,5]

  print $ contains 15 dict      -- True
  print $ pathTo 15 dict        -- Just [10,15]

-- Вспомогательная функция для DictTree
insertDict :: Ord a => a -> DictTree a -> DictTree a
insertDict x (DictTree t) = DictTree (insertBST x t)