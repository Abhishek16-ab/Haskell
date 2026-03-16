import Data.List (find)
import System.IO
import Control.Exception (catch, IOException)

data Product = Product
  { productId   :: Int
  , productName :: String
  , quantity    :: Int
  , price       :: Double
  } deriving (Show, Read, Eq)

type Inventory = [Product]

dataFile :: FilePath
dataFile = "inventory.txt"

saveInventory :: Inventory -> IO ()
saveInventory inv = writeFile dataFile (unlines $ map show inv)

loadInventory :: IO Inventory
loadInventory = do
  content <- readFile dataFile `catch` handler
  let ls = filter (not . null) (lines content)
  return $ map read ls
  where
    handler :: IOException -> IO String
    handler _ = return ""

nextId :: Inventory -> Int
nextId [] = 1
nextId inv = maximum (map productId inv) + 1

addProduct :: Inventory -> String -> Int -> Double -> Inventory
addProduct inv name qty prc =
  inv ++ [Product (nextId inv) name qty prc]

updateStock :: Inventory -> Int -> Int -> Inventory
updateStock inv pid newQty =
  map (\p -> if productId p == pid then p { quantity = newQty } else p) inv

removeProduct :: Inventory -> Int -> Inventory
removeProduct inv pid = filter (\p -> productId p /= pid) inv

findProduct :: Inventory -> Int -> Maybe Product
findProduct inv pid = find (\p -> productId p == pid) inv

separator :: String
separator = replicate 60 '-'

printProduct :: Product -> IO ()
printProduct p =
  putStrLn $ "  [" ++ show (productId p) ++ "] "
          ++ productName p ++ "  |  Qty: "
          ++ show (quantity p) ++ "  |  Price: Rs."
          ++ show (price p)

showInventory :: Inventory -> IO ()
showInventory [] = putStrLn "  (No products in inventory)"
showInventory inv = do
  putStrLn separator
  putStrLn "  ID   Name             Qty    Price"
  putStrLn separator
  mapM_ printProduct inv
  putStrLn separator

printMenu :: IO ()
printMenu = putStrLn $ unlines
  [ ""
  , "  1. Add Product"
  , "  2. Update Stock"
  , "  3. Remove Product"
  , "  4. Show Product List"
  , "  5. Search Product by ID"
  , "  0. Exit"
  , ""
  , "  Enter choice: "
  ]

handleAdd :: Inventory -> IO Inventory
handleAdd inv = do
  putStr "  Product name  : "; hFlush stdout; name <- getLine
  putStr "  Quantity      : "; hFlush stdout; qty  <- readLn :: IO Int
  putStr "  Price (Rs.)   : "; hFlush stdout; prc  <- readLn :: IO Double
  let inv' = addProduct inv name qty prc
  saveInventory inv'
  putStrLn "  Product added!"
  return inv'

handleUpdate :: Inventory -> IO Inventory
handleUpdate inv = do
  putStr "  Product ID to update : "; hFlush stdout; pid    <- readLn :: IO Int
  putStr "  New quantity         : "; hFlush stdout; newQty <- readLn :: IO Int
  case findProduct inv pid of
    Nothing -> do putStrLn "  Product not found."; return inv
    Just _  -> do
      let inv' = updateStock inv pid newQty
      saveInventory inv'
      putStrLn "  Stock updated!"
      return inv'

handleRemove :: Inventory -> IO Inventory
handleRemove inv = do
  putStr "  Product ID to remove : "; hFlush stdout; pid <- readLn :: IO Int
  case findProduct inv pid of
    Nothing -> do putStrLn "  Product not found."; return inv
    Just p  -> do
      putStrLn $ "  Removing: " ++ productName p
      let inv' = removeProduct inv pid
      saveInventory inv'
      putStrLn "  Product removed!"
      return inv'

handleSearch :: Inventory -> IO ()
handleSearch inv = do
  putStr "  Enter Product ID : "; hFlush stdout; pid <- readLn :: IO Int
  case findProduct inv pid of
    Nothing -> putStrLn "  Product not found."
    Just p  -> printProduct p

loop :: Inventory -> IO ()
loop inv = do
  printMenu
  hFlush stdout
  choice <- getLine
  case choice of
    "1" -> handleAdd    inv >>= loop
    "2" -> handleUpdate inv >>= loop
    "3" -> handleRemove inv >>= loop
    "4" -> showInventory inv >> loop inv
    "5" -> handleSearch  inv >> loop inv
    "0" -> putStrLn "  Goodbye!"
    _   -> putStrLn "  Invalid choice." >> loop inv

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  putStrLn separator
  putStrLn "      Haskell Inventory Management System"
  putStrLn separator
  inv <- loadInventory
  putStrLn $ "  Loaded " ++ show (length inv) ++ " product(s) from storage.\n"
  loop inv