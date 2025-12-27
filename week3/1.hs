-- переопределение классов операций , эквиваленции, сложения,  вычитания, больше , меньше


-- main :: IO()
-- main = do   
--     putStrLn $ show $
--         (E == B (2.0::Float) E E)

--     putStrLn $ show $ 
--         len (B (2.0::Float) E E)

-- data T a = E | B a (T a) (T a)
--     deriving Show

-- instance (Eq a) => Eq (T a) where
--     E == E = True
--     (B x1 l1 r1) == (B x2 l2 r2) =
--         (l1 == l2) && (r1 == r2) &&
--         (x1 == x2)
--     _ == _ = False


-- len :: T a -> Int
-- len E = 0
-- len (B _ l r) = 1 + len l + len r

-- Определение дерева
data BST a = BSTEmpty | BSTNode a (BST a) (BST a)
  deriving (Show)

-- Eq: структурное равенство
instance (Eq a) => Eq (BST a) where
  BSTEmpty == BSTEmpty = True
  BSTNode x l1 r1 == BSTNode y l2 r2 = x == y && l1 == l2 && r1 == r2
  _ == _ = False

-- Вспомогательные функции

-- Вставка элемента
insertBST :: (Ord a) => a -> BST a -> BST a
insertBST x BSTEmpty = BSTNode x BSTEmpty BSTEmpty
insertBST x (BSTNode y left right)
  | x < y     = BSTNode y (insertBST x left) right
  | x > y     = BSTNode y left (insertBST x right)
  | otherwise = BSTNode y left right  -- дубликаты игнорируются

-- Обход (in-order, возвращает отсортированный список для BST)
traverseTree :: BST a -> [a]
traverseTree BSTEmpty = []
traverseTree (BSTNode x left right) = traverseTree left ++ [x] ++ traverseTree right

-- Удаление элемента
deleteBST :: (Ord a) => a -> BST a -> BST a
deleteBST _ BSTEmpty = BSTEmpty
deleteBST x (BSTNode y left right)
  | x < y     = BSTNode y (deleteBST x left) right
  | x > y     = BSTNode y left (deleteBST x right)
  | otherwise = merge left right
  where
    merge BSTEmpty r = r
    merge l BSTEmpty = l
    merge l r = let (minVal, r') = deleteMin r
                in BSTNode minVal l r'
    deleteMin (BSTNode x BSTEmpty r) = (x, r)
    deleteMin (BSTNode x l r) = let (v, l') = deleteMin l
                                in (v, BSTNode x l' r)
    deleteMin BSTEmpty = error "deleteMin on empty tree"

-- Functor
instance Functor BST where
  fmap _ BSTEmpty = BSTEmpty
  fmap f (BSTNode x l r) = BSTNode (f x) (fmap f l) (fmap f r)

-- Num: арифметика на деревьях
instance (Num a, Ord a) => Num (BST a) where
  t1 + t2 = foldl (flip insertBST) t1 (traverseTree t2)
  t1 - t2 = foldl (flip deleteBST) t1 (traverseTree t2)
  t1 * t2 = error "(*) is not defined for BST"
  negate  = fmap negate
  abs     = fmap abs
  signum  = fmap signum
  fromInteger n = BSTNode (fromInteger n) BSTEmpty BSTEmpty

-- Логические вспомогательные функции
isEmpty :: BST a -> Bool
isEmpty BSTEmpty = True
isEmpty _        = False

(.&&.) :: BST a -> BST a -> Bool
t1 .&&. t2 = not (isEmpty t1) && not (isEmpty t2)

(.||.) :: BST a -> BST a -> Bool
t1 .||. t2 = not (isEmpty t1) || not (isEmpty t2)

-- Тестирование
main :: IO ()
main = do
  -- Создаём деревья
  let tree1 = foldl (flip insertBST) BSTEmpty [5, 3, 7, 1, 4]
      tree2 = foldl (flip insertBST) BSTEmpty [6, 8, 2]

  putStrLn "=== Исходные деревья ==="
  print tree1
  print tree2

  putStrLn "\n=== Сложение (объединение) ==="
  let sumTree = tree1 + tree2
  print sumTree
  print $ traverseTree sumTree  -- отсортировано

  putStrLn "\n=== Вычитание (tree1 - tree2) ==="
  let diffTree = tree1 - tree2
  print diffTree
  print $ traverseTree diffTree

  putStrLn "\n=== Отрицание (negate tree1) ==="
  let negTree = negate tree1
  print negTree
  print $ traverseTree negTree

  putStrLn "\n=== Логические операции ==="
  print $ tree1 .&&. tree2   -- True
  print $ BSTEmpty .||. tree1 -- True
  print $ BSTEmpty .&&. BSTEmpty -- False

  putStrLn "\n=== fromInteger ==="
  let single = fromInteger 42 :: BST Integer
  print single