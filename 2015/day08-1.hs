solution :: String -> Int
solution = sum . map ((+ 2) . countAll) . lines

countAll :: String -> Int
countAll "" = 0
countAll ('\\' : '\\' : xs) = 1 + countAll xs
countAll ('\\' : '"' : xs) = 1 + countAll xs
countAll ('\\' : 'x' : _ : _ : xs) = 3 + countAll xs
countAll (_ : xs) = countAll xs

main :: IO ()
main = do readFile "day08.dat" >>= print . solution
