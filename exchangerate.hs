-- List of lists untuk menyimpan nilai tukar
-- Format: [["USD", "IDR", 15200.0], ["USD", "EUR", 0.85], ["EUR", "IDR", 17800.0]]
type ExchangeRate = [[String]]

exchangeRates :: ExchangeRate
exchangeRates =
    [ ["USD", "IDR", "15200.0"]
    , ["USD", "EUR", "0.85"]
    , ["EUR", "IDR", "17800.0"]
    , ["IDR", "USD", "0.000066"]
    , ["EUR", "USD", "1.18"]
    ]

-- Fungsi untuk mencari nilai tukar menggunakan rekursi
findRate :: String -> String -> ExchangeRate -> Maybe Double
findRate _ _ [] = Nothing  -- Basis rekursi: Jika daftar kosong, kembalikan Nothing
findRate from to (x:xs)
    | head x == from && x !! 1 == to = Just (read (x !! 2) :: Double) -- Cocok, kembalikan nilai tukar
    | otherwise = findRate from to xs  -- Rekursi pada sisa elemen dalam list

-- Fungsi untuk format angka agar tidak menggunakan notasi eksponensial
formatNumber :: Double -> String
formatNumber num =
    let str = show num
    in if '.' `elem` str
       then let (intPart, decPart) = span (/= '.') str
                formattedDec = take 2 (drop 1 decPart) ++ replicate (2 - length (take 2 (drop 1 decPart))) '0'
            in intPart ++ "." ++ formattedDec
       else str ++ ".00"

-- Fungsi untuk konversi mata uang
convertCurrency :: String -> String -> Double -> ExchangeRate -> Maybe Double
convertCurrency from to amount rates =
    case findRate from to rates of  -- Memanggil fungsi rekursif untuk mencari nilai tukar
        Just rate -> Just (amount * rate)
        Nothing -> Nothing

-- Program utama
main :: IO ()
main = do
    putStrLn "Masukkan mata uang asal :"
    from <- getLine
    putStrLn "Masukkan mata uang tujuan :"
    to <- getLine
    putStrLn "Masukkan jumlah uang:"
    inputAmount <- getLine
    let amount = read inputAmount :: Double

    -- Konversi mata uang
    let result = convertCurrency from to amount exchangeRates

    -- Output hasil konversi
    case result of
        Just convertedAmount ->
            putStrLn $ "Hasil: " ++ formatNumber amount ++ " " ++ from ++ " = " ++ formatNumber convertedAmount ++ " " ++ to
        Nothing ->
            putStrLn $ "Nilai tukar dari " ++ from ++ " ke " ++ to ++ " tidak ditemukan."
