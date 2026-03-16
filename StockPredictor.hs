-- StockPredictor.hs
-- Pure Haskell stock predictor - no dependencies, no file I/O
-- Load in GHCi: :load StockPredictor.hs
-- Then run:     main

import Data.List (intercalate)

-- Types

data Stock = Stock
  { stockId   :: String
  , stockName :: String
  , sector    :: String
  , basePrice :: Double
  } deriving Show

data DayPred = DayPred
  { dayNum    :: Int
  , predDate  :: String
  , predPrice :: Double
  } deriving Show

data Forecast = Forecast
  { fStock     :: Stock
  , fHistory   :: [Double]
  , fPreds     :: [DayPred]
  , fCurrent   :: Double
  , fMean90    :: Double
  , fHistVol   :: Double
  , fAvgReturn :: Double
  }

-- All Stocks

allStocks :: [Stock]
allStocks =
  [ Stock "AAPL"  "Apple Inc."       "Technology"     178.0
  , Stock "GOOGL" "Alphabet Inc."    "Technology"     140.0
  , Stock "TSLA"  "Tesla Inc."       "EV/Auto"        220.0
  , Stock "AMZN"  "Amazon.com"       "E-Commerce"     185.0
  , Stock "MSFT"  "Microsoft Corp."  "Technology"     415.0
  , Stock "NVDA"  "NVIDIA Corp."     "Semiconductors" 875.0
  , Stock "META"  "Meta Platforms"   "Social Media"   510.0
  , Stock "NFLX"  "Netflix Inc."     "Streaming"      630.0
  ]

-- Seeded PRNG

type Seed = Int

nextSeed :: Seed -> Seed
nextSeed s = (s * 1664525 + 1013904223) `mod` (2^32)

randDouble :: Seed -> (Double, Seed)
randDouble s =
  let s' = nextSeed s
  in (fromIntegral (abs s') / fromIntegral (2^32 :: Int), s')

-- History Generation

generateHistory :: Stock -> [Double]
generateHistory stock =
  let seed0 = floor (basePrice stock * 31)
      go price 0 _    = [price]
      go price n seed =
        let (r, seed') = randDouble seed
            volatility = (r - 0.48) * basePrice stock * 0.025
            trend      = basePrice stock * 0.0005
            newPrice   = max (price + volatility + trend) (basePrice stock * 0.4)
        in price : go newPrice (n-1) seed'
  in go (basePrice stock) 365 seed0

-- Statistics

listMean :: [Double] -> Double
listMean xs = sum xs / fromIntegral (length xs)

listStdDev :: [Double] -> Double
listStdDev xs =
  let m        = listMean xs
      variance = listMean (map (\x -> (x-m)*(x-m)) xs)
  in sqrt variance

dailyReturns :: [Double] -> [Double]
dailyReturns prices =
  zipWith (\a b -> (b - a) / a) prices (tail prices)

-- Prediction: Momentum + Mean Reversion + Volatility

predictPrices :: Stock -> [Double] -> Seed -> Seed -> [Double]
predictPrices stock history s2 s3 =
  let recent30 = drop (length history - 30) history
      recent90 = drop (length history - 90) history
      returns  = dailyReturns recent30
      avgRet   = listMean returns
      histVol  = listStdDev returns
      meanP    = listMean recent90
      startP   = last history

      go _ _ 0 _ _      = []
      go price mom sa sb n =
        let (r2,   sa')  = randDouble sa
            (r3a,  sb')  = randDouble sb
            (r3b,  sb'') = randDouble sb'
            reversion    = 0.03 * (meanP - price) / meanP
            newMom       = mom * 0.95 + avgRet * 0.05
            shock        = (r2 - 0.5) * 2.0 * histVol * price
            swing        = if r3a < 0.10
                           then (r3b - 0.5) * histVol * price * 4.0
                           else 0.0
            newPrice     = max
                             (price * (1.0 + newMom + reversion) + shock + swing)
                             (basePrice stock * 0.25)
        in newPrice : go newPrice newMom sa' sb'' (n-1)

  in go startP avgRet s2 s3 365

-- Date Arithmetic

daysInMonth :: Int -> Int -> Int
daysInMonth yr mo
  | mo `elem` [1,3,5,7,8,10,12]                                  = 31
  | mo `elem` [4,6,9,11]                                          = 30
  | (yr `mod` 4 == 0 && yr `mod` 100 /= 0) || yr `mod` 400 == 0 = 29
  | otherwise                                                     = 28

addDays :: (Int,Int,Int) -> Int -> (Int,Int,Int)
addDays (y,m,d) 0 = (y,m,d)
addDays (y,m,d) n =
  let dim     = daysInMonth y m
  in if d + n <= dim
     then (y, m, d+n)
     else let overflow = n - (dim - d + 1)
              (m',y')  = if m==12 then (1,y+1) else (m+1,y)
          in addDays (y',m',1) overflow

pad2 :: Int -> String
pad2 n = if n < 10 then "0"++show n else show n

formatDate :: (Int,Int,Int) -> String
formatDate (y,m,d) = show y ++"-"++ pad2 m ++"-"++ pad2 d

futureDates :: [String]
futureDates = map (formatDate . addDays (2025,1,2)) [0..364]

-- Build Forecast

buildForecast :: Stock -> Forecast
buildForecast stock =
  let history  = generateHistory stock
      s2       = floor (basePrice stock * 97)
      s3       = floor (basePrice stock * 53)
      prices   = predictPrices stock history s2 s3
      current  = last history
      recent30 = drop (length history - 30) history
      recent90 = drop (length history - 90) history
      returns  = dailyReturns recent30
      preds    = zipWith3
                   (\n date price -> DayPred n date price)
                   [1..365] futureDates prices
  in Forecast
       { fStock     = stock
       , fHistory   = history
       , fPreds     = preds
       , fCurrent   = current
       , fMean90    = listMean recent90
       , fHistVol   = listStdDev returns
       , fAvgReturn = listMean returns
       }

-- Formatting

showP :: Double -> String
showP p =
  let r     = fromIntegral (round (p * 100) :: Int) / 100.0 :: Double
      whole = floor r :: Int
      frac  = round ((r - fromIntegral whole) * 100) :: Int
  in "$" ++ show whole ++ "." ++ (if frac < 10 then "0" else "") ++ show frac

showPct :: Double -> String
showPct p =
  let r     = fromIntegral (round (p * 100) :: Int) / 100.0 :: Double
      sign  = if r >= 0 then "+" else "-"
      whole = floor (abs r) :: Int
      frac  = round ((abs r - fromIntegral whole) * 100) :: Int
  in sign ++ show whole ++ "." ++ (if frac < 10 then "0" else "") ++ show frac ++ "%"

padR :: Int -> String -> String
padR n s = take n (s ++ repeat ' ')

signal :: Forecast -> String
signal fc =
  let p365    = predPrice (fPreds fc !! 364)
      current = fCurrent fc
      chg     = (p365 - current) / current
      vol     = fHistVol fc
  in if chg > 0.15 && vol < 0.02 then "STRONG BUY"
     else if chg > 0.05          then "BUY"
     else if chg > (-0.05)       then "HOLD"
     else if chg > (-0.15)       then "SELL"
     else                             "STRONG SELL"

-- ASCII spark line (no unicode blocks)
sparkLine :: [Double] -> Int -> String
sparkLine prices width =
  let minP   = minimum prices
      maxP   = maximum prices
      range  = maxP - minP
      step   = max 1 (length prices `div` width)
      sample = [prices !! (i * step) | i <- [0..width-1], i*step < length prices]
      chars  = " .-+*#@"
      encode v = if range == 0 then '-'
                 else chars !! min 6 (floor (fromIntegral (length chars) * (v - minP) / range))
  in map encode sample

-- Display Functions

printStockList :: IO ()
printStockList = do
  putStrLn ""
  putStrLn "+============================================================+"
  putStrLn "|       STOCKORACLE  --  Haskell Prediction Engine          |"
  putStrLn "+============================================================+"
  putStrLn ""
  putStrLn $ padR 8 "TICKER" ++ padR 22 "NAME" ++ padR 16 "SECTOR" ++ padR 12 "PRICE" ++ "CHANGE"
  putStrLn (replicate 72 '-')
  mapM_ printStockRow allStocks
  putStrLn ""
  putStrLn "Commands:"
  putStrLn "  predict \"AAPL\"                       -- full 1-year forecast"
  putStrLn "  summary \"TSLA\"                       -- quick stats"
  putStrLn "  compare [\"AAPL\",\"MSFT\",\"NVDA\"]       -- side by side"
  putStrLn "  topPicks                              -- best predicted gainers"
  putStrLn ""

printStockRow :: Stock -> IO ()
printStockRow stock = do
  let history = generateHistory stock
      current = last history
      change  = (current - basePrice stock) / basePrice stock * 100
      arrow   = if change >= 0 then "  /\\ " else "  \\/ "
  putStrLn $ padR 8 (stockId stock)
          ++ padR 22 (stockName stock)
          ++ padR 16 (sector stock)
          ++ padR 12 (showP current)
          ++ arrow ++ showPct change

printForecast :: Forecast -> IO ()
printForecast fc = do
  let s       = fStock fc
      preds   = fPreds fc
      prices  = map predPrice preds
      current = fCurrent fc
      p30     = predPrice (preds !! 29)
      p90     = predPrice (preds !! 89)
      p180    = predPrice (preds !! 179)
      p365    = predPrice (preds !! 364)
      minP    = minimum prices
      maxP    = maximum prices
      upDays  = length (filter (\d -> predPrice d > current) preds)
      dnDays  = 365 - upDays

  putStrLn ""
  putStrLn $ "+-- " ++ stockId s ++ " | " ++ stockName s ++ " | " ++ sector s ++ " --+"
  putStrLn $ "  Current Price  : " ++ showP current
  putStrLn $ "  90-day Mean    : " ++ showP (fMean90 fc)
  putStrLn $ "  Daily Volatil  : " ++ showPct (fHistVol fc * 100)
  putStrLn $ "  Avg Daily Ret  : " ++ showPct (fAvgReturn fc * 100)
  putStrLn ""
  putStrLn "  -- Prediction Targets --"
  putStrLn $ "  30  days : " ++ padR 12 (showP p30)  ++ "(" ++ showPct ((p30  - current)/current*100) ++ ")"
  putStrLn $ "  90  days : " ++ padR 12 (showP p90)  ++ "(" ++ showPct ((p90  - current)/current*100) ++ ")"
  putStrLn $ "  180 days : " ++ padR 12 (showP p180) ++ "(" ++ showPct ((p180 - current)/current*100) ++ ")"
  putStrLn $ "  365 days : " ++ padR 12 (showP p365) ++ "(" ++ showPct ((p365 - current)/current*100) ++ ")"
  putStrLn ""
  putStrLn "  -- Range --"
  putStrLn $ "  Min    : " ++ showP minP
  putStrLn $ "  Max    : " ++ showP maxP
  putStrLn $ "  Spread : " ++ showPct ((maxP - minP) / current * 100)
  putStrLn ""
  putStrLn "  -- Sentiment --"
  putStrLn $ "  UP days   : " ++ show upDays ++ " / 365"
  putStrLn $ "  DOWN days : " ++ show dnDays ++ " / 365"
  putStrLn $ "  Bias      : " ++ if upDays > 182 then "BULLISH" else "BEARISH"
  putStrLn $ "  Signal    : " ++ signal fc
  putStrLn ""
  putStrLn "  -- Price Trend (ASCII chart, next 365 days) --"
  putStrLn $ "  " ++ showP maxP
  putStrLn $ "  |" ++ sparkLine prices 50
  putStrLn $ "  " ++ showP minP
  putStrLn ""
  putStrLn "  -- Next 14 Days --"
  putStrLn $ "  " ++ padR 6 "Day" ++ padR 14 "Date" ++ padR 12 "Price" ++ padR 10 "Change" ++ "Dir"
  putStrLn $ "  " ++ replicate 46 '-'
  mapM_ (printDayRow current) (take 14 preds)
  putStrLn ""

printDayRow :: Double -> DayPred -> IO ()
printDayRow current dp = do
  let chg   = predPrice dp - current
      pct   = chg / current * 100
      arrow = if chg >= 0 then " UP" else "DOWN"
  putStrLn $ "  " ++ padR 6 ("+" ++ show (dayNum dp))
          ++ padR 14 (predDate dp)
          ++ padR 12 (showP (predPrice dp))
          ++ padR 10 (showPct pct)
          ++ arrow

printSummary :: Forecast -> IO ()
printSummary fc = do
  let s       = fStock fc
      prices  = map predPrice (fPreds fc)
      current = fCurrent fc
      p365    = last prices
      minP    = minimum prices
      maxP    = maximum prices
      upDays  = length (filter (> current) prices)
  putStrLn ""
  putStrLn $ "  " ++ stockId s ++ "  --  " ++ stockName s
  putStrLn $ "  Current  : " ++ showP current
  putStrLn $ "  1yr tgt  : " ++ showP p365 ++ "  (" ++ showPct ((p365-current)/current*100) ++ ")"
  putStrLn $ "  Range    : " ++ showP minP ++ " to " ++ showP maxP
  putStrLn $ "  Volatil  : " ++ showPct (fHistVol fc * 100) ++ " daily"
  putStrLn $ "  Up days  : " ++ show upDays ++ " / 365"
  putStrLn $ "  Signal   : " ++ signal fc
  putStrLn ""

printComparison :: [String] -> IO ()
printComparison ids = do
  let stocks    = filter (\s -> stockId s `elem` ids) allStocks
      forecasts = map buildForecast stocks
  putStrLn ""
  putStrLn $ padR 8 "TICKER" ++ padR 12 "CURRENT" ++ padR 10 "30d" ++ padR 10 "90d" ++ padR 10 "1yr" ++ padR 10 "VOL" ++ "SIGNAL"
  putStrLn (replicate 68 '-')
  mapM_ (\fc -> do
    let prices  = map predPrice (fPreds fc)
        current = fCurrent fc
        p30     = predPrice (fPreds fc !! 29)
        p90     = predPrice (fPreds fc !! 89)
        p365    = last prices
    putStrLn $ padR 8  (stockId (fStock fc))
            ++ padR 12 (showP current)
            ++ padR 10 (showPct ((p30 -current)/current*100))
            ++ padR 10 (showPct ((p90 -current)/current*100))
            ++ padR 10 (showPct ((p365-current)/current*100))
            ++ padR 10 (showPct (fHistVol fc * 100))
            ++ signal fc
    ) forecasts
  putStrLn ""

insertSorted :: (Double, a) -> [(Double, a)] -> [(Double, a)]
insertSorted x [] = [x]
insertSorted x@(k,_) (y@(l,_):ys)
  | k <= l    = x : y : ys
  | otherwise = y : insertSorted x ys

printTopPicks :: IO ()
printTopPicks = do
  let forecasts = map buildForecast allStocks
      scored    = map (\fc ->
                    let p365    = predPrice (fPreds fc !! 364)
                        current = fCurrent fc
                    in ((p365 - current) / current, fc)) forecasts
      ranked    = reverse $ map snd $ foldr insertSorted [] scored
  putStrLn ""
  putStrLn "  -- Top Picks by 1-Year Predicted Gain --"
  putStrLn ""
  putStrLn $ "  " ++ padR 6 "RANK" ++ padR 8 "TICKER" ++ padR 12 "NOW" ++ padR 12 "1yr TGT" ++ padR 10 "GAIN" ++ "SIGNAL"
  putStrLn $ "  " ++ replicate 54 '-'
  mapM_ (\(rank, fc) -> do
    let current = fCurrent fc
        p365    = predPrice (fPreds fc !! 364)
    putStrLn $ "  " ++ padR 6 ("#"++show rank)
            ++ padR 8  (stockId (fStock fc))
            ++ padR 12 (showP current)
            ++ padR 12 (showP p365)
            ++ padR 10 (showPct ((p365-current)/current*100))
            ++ signal fc
    ) (zip [1..] ranked)
  putStrLn ""

-- Public API

main :: IO ()
main = printStockList

predict :: String -> IO ()
predict sid =
  case filter (\s -> stockId s == sid) allStocks of
    []    -> putStrLn $ "Unknown: " ++ sid ++ ". Options: AAPL GOOGL TSLA AMZN MSFT NVDA META NFLX"
    (s:_) -> printForecast (buildForecast s)

summary :: String -> IO ()
summary sid =
  case filter (\s -> stockId s == sid) allStocks of
    []    -> putStrLn $ "Unknown: " ++ sid
    (s:_) -> printSummary (buildForecast s)

compare :: [String] -> IO ()
compare = printComparison

topPicks :: IO ()
topPicks = printTopPicks
