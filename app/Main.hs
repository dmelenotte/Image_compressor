{-
-- EPITECH PROJECT, 2025
-- main.hs
-- File description:
-- Main file
-}

import System.Environment
import System.Exit
import Text.Read
import Data.Maybe (fromMaybe, fromJust)
import System.IO (readFile)
import Text.Read (readMaybe)
import Control.Exception (catch)
import Data.Word
import Data.Char (isDigit)
import System.Random
import GHC.Float (int2Float)

data Cluster = Cluster {clusters::[((Float, Float, Float), [Pixel], Int)]} deriving (Eq, Show)
data Pictures = Pictures {picture::[Pixel]} deriving (Eq, Show)
data Pixel = Pixel{ pos::(Int, Int), pixelcolor::Color}deriving (Eq, Show)
data Color = Color{r::Word8, g::Word8, b::Word8}deriving (Eq, Show)

data Arguments = Arguments
  { number :: Maybe Int
  , convergence :: Maybe Float
  , path :: Maybe String
  } deriving (Eq)

defaultConf :: Arguments
defaultConf = Arguments
  { number = Nothing
  , convergence = Just 0
  , path = Nothing
  }

defaultCluster :: Cluster
defaultCluster = Cluster
  { clusters = []
  }

defaultPixel :: Pixel
defaultPixel = Pixel
  { pos = (0, 0)
  , pixelcolor = Color 0 0 0
  }

defaultColor :: Color
defaultColor = Color
  { r = 0
  , g = 0
  , b = 0
  }

defaultPicture :: Pictures
defaultPicture = Pictures
  { picture = []
  }

checkEmptyArgs :: [String] -> IO ()
checkEmptyArgs [] = putStrLn "no arguments given." >>
  exitWith (ExitFailure 84)
checkEmptyArgs _ = return ()

readArgs :: Arguments -> [String] -> Maybe Arguments
readArgs args [] = if (path args == Nothing) || (convergence args == Nothing)||
  (path args == Nothing) then Nothing else Just args
readArgs args (x:y:xs)
 | Just newArgs <- updateArgs args x y = readArgs newArgs xs
 | otherwise = Nothing
readArgs _ _ = Nothing

updateArgs :: Arguments -> String -> String -> Maybe Arguments
updateArgs args key value = case key of
  "-n" -> readMaybe value >>= \v -> Just args { number = Just v }
  "-l" -> readMaybe value >>= \v -> Just args { convergence = Just v }
  "-f" -> Just args { path = Just value }
  _ -> Nothing

checkArgs :: [String] -> IO (Maybe Arguments)
checkArgs args = checkEmptyArgs args >> 
  case readArgs defaultConf args of
    Nothing -> putStrLn "USAGE: ./imageCompressor -n N -l L -f F\n \n" >>
       putStrLn "   N number of colors in the final image" >>
       putStrLn "   L convergence limit">>
       putStrLn "   F path to the file containing the colors of the pixels"
       >> exitWith (ExitFailure 84)
     >> return Nothing
    Just validArgs -> return (Just validArgs)

processFile :: Arguments -> IO String
processFile validArgs = do
  let fileName = fromJust (path validArgs)
  fileContent <- catch (readFile fileName) handleReadError
  return fileContent
  where
    handleReadError :: IOError -> IO String
    handleReadError _ = putStrLn "Error: Unable to read file." >>
     exitWith (ExitFailure 84) >> return ""

parseColor :: String -> Color
parseColor [] = defaultColor
parseColor str = defaultColor { r = let [r, g, b] = take 3 $ extractInts str
in fromIntegral r, g = let [r, g, b] = take 3 $ extractInts str in 
  fromIntegral g , b = let [r, g, b] = take 3 $ extractInts str in 
    fromIntegral b }

parsePixel :: String -> Pixel
parsePixel [] = defaultPixel
parsePixel str = defaultPixel { 
  pos = let [x, y] = take 2 $ extractInts $ head $ splitOn ' ' str in (x, y),
  pixelcolor = parseColor $ last $ splitOn ' ' str }

parsePicture :: String -> Pictures
parsePicture [] = defaultPicture
parsePicture (_:xs) = defaultPicture { picture = map parsePixel (lines xs) }

extractInts :: String -> [Int]
extractInts str =
  map read (filter (not . null) 
  (splitOn ',' (filter (\c -> isDigit c || c == ',') str)))

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn _ [] = []
splitOn delimiter s = case break (== delimiter) s of
    (h, []) -> [h]
    (h, t)  -> h : splitOn delimiter (drop 1 t)

randomtest :: Int -> IO (Int)
randomtest n = do
  test <- randomRIO (0, n :: Int)
  return test

getcolor :: Int -> [Pixel] -> Color
getcolor 0 (p:ps) = pixelcolor p
getcolor n (p:ps) = getcolor (n - 1) ps

initialazeCluster :: Pictures -> Int -> IO ((Float, Float, Float), [Pixel], Int)
initialazeCluster p n = do
  x <- randomtest (length (picture p))
  let (Color ca cb cc) = getcolor x (picture p)
  let a = int2Float (fromIntegral ca)
  let b = int2Float (fromIntegral cb)
  let c = int2Float (fromIntegral cc)
  return ((a, b, c), [], 0)

createCluster :: Pictures -> Int -> IO Cluster
createCluster p 0 = exitWith (ExitFailure 84)
createCluster p nb = do
  clustersList <- mapM (initialazeCluster p) [1..nb]
  return defaultCluster {clusters = clustersList}

distance :: Color -> ((Float, Float, Float), [Pixel], Int) -> Float
distance (Color r g b) ((cr, cg, cb), p, n) =
  (fromIntegral r - cr)^2 + (fromIntegral g - cg)^2 + (fromIntegral b - cb)^2

clusternb :: Color -> [((Float, Float, Float), [Pixel], Int)] -> Float-> Int -> Int
clusternb c [] dist n = n
clusternb c (x:xs) dist n
  | dist == distance c x = n
  | dist /= distance c x = clusternb c xs dist n+1

updateIndex :: Int -> Pixel -> [((Float, Float, Float), [Pixel], Int)] -> [((Float, Float, Float), [Pixel], Int)]
updateIndex n pix ((x, p, l):xs)
  | n <= 0 = (x, pix:p, l) : xs
  | otherwise = (x, p, l) : updateIndex (n - 1) pix xs

updateCluster :: Pixel -> [((Float, Float, Float), [Pixel], Int)] -> [((Float, Float, Float), [Pixel], Int)]
updateCluster pix (x:xs) = updateIndex idx pix (x:xs)
  where
    minDist = minimum $ map (\x -> distance (pixelcolor pix) x) (x:xs)
    idx = clusternb (pixelcolor pix) (x:xs) minDist 0

updateClosest :: [Pixel] -> Cluster -> Cluster
updateClosest [] list = list
updateClosest (x:xs) list =
  updateClosest xs list {clusters = (updateCluster x (clusters list))}
  

sumColors :: (Int, Int, Int) -> Int -> [Pixel] -> ((Int, Int, Int), Int)
sumColors (acR, acG, acB) n (x:xs) =
  let
    (Color r g b) = pixelcolor x
  in
    sumColors (acR + (fromIntegral r), acG +
    (fromIntegral g), acB + (fromIntegral b)) (n+1) xs
sumColors (acR, acG, acB) n [] = ((acR, acG, acB), n)

average :: ((Float, Float, Float), [Pixel], Int) -> (Float, Float, Float)
average ((cr, cg, cb), pix, l) = (avgR, avgG, avgB)
  where
    ((sumR, sumG, sumB), n) = sumColors (0, 0, 0) 0 pix
    avgR = if n /= 0 then (fromIntegral sumR) / (fromIntegral n) else cr
    avgG = if n /= 0 then (fromIntegral sumG) / (fromIntegral n) else cg
    avgB = if n /= 0 then (fromIntegral  sumB) / (fromIntegral n) else cb

processCluster :: Float -> ((Float, Float, Float), [Pixel], Int) -> ((Float, Float, Float), [Pixel], Int)
processCluster l ((cr, cg, cb), pixels, n) =
  let
    (avgR, avgG, avgB) = average ((cr, cg, cb), pixels, n)
    newLimite = if (avgR < (cr - l) || avgR > (cr + l)) &&
      (avgG < (cg - l) || avgG > (cg + l)) &&
      (avgB < (cb - l) || avgB > (cb + l)) then n + 1 else n
  in
    ((avgR, avgG, avgB), pixels, newLimite)

limit :: Float -> Cluster -> Cluster
limit l c = 
  let
    newClusters = map (processCluster l) (clusters c)
  in
    Cluster { clusters = newClusters}

breaklimit :: [((Float, Float, Float), [Pixel], Int)] -> Int
breaklimit ((x, p, l):xs) = l + breaklimit xs
breaklimit [] = 0

droppixels :: ((Float, Float, Float), [Pixel], Int) -> ((Float, Float, Float), [Pixel], Int)
droppixels ((r, g, b), p, l) = ((r, g, b), [], 0)

algo :: Float -> Cluster-> Pictures -> IO Cluster
algo l c p = if breaklimit (clusters fill) == 0 then
  return fill else algo l (c {clusters = map droppixels (clusters fill)}) p
  where
    fill = limit l (updateClosest (picture p) c)

printCluster :: Cluster -> IO ()
printCluster c = mapM_ printCluster' (clusters c)
  where
    printCluster' ((r, g, b), pixels, _) =
      putStrLn "--" >>
      putStrLn ("(" ++ show (round r :: Int) ++ "," ++
      show (round g :: Int) ++ "," ++ show (round b :: Int) ++ ")") >>
      putStrLn "-" >>
      mapM_ printPixel pixels

printPixel :: Pixel -> IO ()
printPixel (Pixel (x, y) (Color r g b)) =
  putStrLn ("(" ++ show x ++ "," ++ show y ++
  ") (" ++ show r ++ "," ++ show g ++ "," ++ show b ++ ")")

process :: Arguments -> IO ()
process validArgs = do
  fileContent <- processFile validArgs
  let parsedPicture = parsePicture fileContent
  clusters <- createCluster parsedPicture (fromJust (number validArgs))
  finalClusters <- algo (fromJust (convergence validArgs))
    clusters parsedPicture
  printCluster finalClusters

main :: IO ()
main = do
  args <- getArgs
  checkArgs args >>= maybe (exitWith (ExitFailure 84)) process
