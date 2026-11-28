f1 [] _ = (True, 0)
f1 (x:xs) ys
    | x <= 0 = f1 xs ys
    | elem x ys =
        let (r, s) = f1 xs ys
        in (r, s + 1)
    | otherwise = (False, 1)

f2 [] _ = (True, 0)
f2 (x:xs) ys
    | x >= 0 = f2 xs ys
    | not (elem x ys) =
        let (r, s) = f2 xs ys
        in (r, s + 1)
    | otherwise = (False, 1)

f3 xs ys = (length (filter (\x -> all (< x) ys) xs), length xs)

f4 [] = return 0
f4 (x:xs) = do
    print x
    s <- f4 xs
    return (s + 1)

f5 [] _ = (Nothing, 0)
f5 (x:xs) n =
    let (r, s) = f5 xs n
    in if x > n
       then case r of
            Nothing -> (Just x, s + 1)
            Just y  -> (Just (max x y), s + 1)
       else (r, s + 1)

main = do
    let a = [1, -2, 3, 5, -7, 8]
    let b = [1, 2, -6, 3, 4, 5]

    print (f1 a b)
    print (f2 a b)
    print (f3 a b)

    s <- f4 a
    putStrLn ("Steps: " ++ show s)

    print (f5 a 2)
