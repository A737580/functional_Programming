-- Вычисляет n-й элемент степенного ряда: x^n
powerSeriesElement :: Double -> Int -> Double
powerSeriesElement x n = x ^ n

summatorial :: Int -> Int
summatorial n = sum [1..n]


main = do
    putStrLn "Элементы степенного ряда x^n:"
    putStrLn $ "x=2, n=3: " ++ show (powerSeriesElement 2 3)    -- 8.0
    putStrLn $ "x=3, n=4: " ++ show (powerSeriesElement 3 4)    -- 81.0

    -- "Сумматориал" - суммирует числа от 1 до n
    putStrLn "Сумматориал (сумма чисел от 1 до n):"
    putStrLn $ "summatorial 1 = " ++ show (summatorial 1)    -- 1
    putStrLn $ "summatorial 3 = " ++ show (summatorial 3)    -- 6 (1+2+3)
    putStrLn $ "summatorial 5 = " ++ show (summatorial 5)    -- 15 (1+2+3+4+5)


    fact:: Int->interactiveDemo
    fact 0=1
    fact n = n*fact(n-1)

    fact_r :: Int->Int->Int
    fact_r k 0 = k 
    fact_r k n = fact_r(k*n)(n-1)

    fact_rec::Int -> Int
    fact_rec:: fact_r 1

