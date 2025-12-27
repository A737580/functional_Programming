-- Обычная рекурсия
seriesA :: Double -> Int -> Double
seriesA x 0 = 1
seriesA x n = x * seriesA x (n - 1)

-- Хвостовая рекурсия
seriesA' :: Double -> Int -> Double
seriesA' x n = go n 1
  where
    go 0 acc = acc
    go k acc = go (k - 1) (acc * x)


-- Обычная рекурсия
seriesB :: Int -> Int
seriesB 0 = 0
seriesB n = n + seriesB (n - 1)

-- Хвостовая рекурсия
seriesB' :: Int -> Int
seriesB' n = go n 0
  where
    go 0 acc = acc
    go k acc = go (k - 1) (acc + k)


-- Обычная рекурсия
seriesC :: Int -> Int
seriesC 0 = 0
seriesC n = seriesB(n) + seriesC(n-1)

-- Хвостовая рекурсия
seriesC' :: Int -> Int
seriesC' n = go n 0
  where
    go 0 acc = acc
    go k acc = go (k - 1) (acc + seriesB(k))


-- Обычная рекурсия: сумма x^(-1) + x^(-2) + ... + x^(-n)
seriesD :: Double -> Int -> Double
seriesD _ 0 = 0
seriesD x n = (x ** fromIntegral (-n)) + seriesD x (n - 1)

-- Хвостовая рекурсия
seriesD' :: Double -> Int -> Double
seriesD' x n = go n 0
  where
    go 0 acc = acc
    go k acc = go (k - 1) (acc + x ** fromIntegral (-k))

-- Обычная рекурсия: сумма x^(-1) + x^(-2) + ... + x^(-n)
seriesF :: Int -> Int
seriesF 0 = 1
seriesF n = n * seriesF(n-1)

-- Хвостовая рекурсия
seriesF' :: Int -> Int
seriesF' n = go n 0
  where
    go 0 acc = acc
    go k acc = go (k - 1) (acc + x ** fromIntegral (-k))


-- Тестирование
main :: IO ()
main = do
    putStrLn "\n--- Часть 1: ряды ---"

    putStrLn "1a (x^n)"
    print $ seriesA 2 3      -- 8.0
    print $ seriesA' 2 3     -- 8.0

    putStrLn "\n1b (x + ... + x(n))"
    print $ seriesB 3      -- 0.875
    print $ seriesB' 3     -- 0.875

    putStrLn "\n1c (x + x^2 + ... + x^n)"
    print $ seriesC 3      -- 14.0
    print $ seriesC' 3     -- 14.0

    putStrLn "\n1d (x^(-1) + ... + x^(-n))"
    print $ seriesD 4 2      -- 0.3125
    print $ seriesD' 4 2     -- 0.3125
