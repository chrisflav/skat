module Skat.Utils where

import System.Random
import Text.Read
import qualified Data.ByteString.Char8 as B (ByteString, unpack, pack)
import qualified Data.Text as T (Text, unpack, pack)
import Data.List (foldl')

shuffle :: StdGen -> [a] -> [a]
shuffle g xs = shuffle' (randoms g) xs

shuffle' :: [Int] -> [a] -> [a]
shuffle' _      [] = []
shuffle' (i:is) xs = let (firsts, rest) = splitAt (1 + i `mod` length xs) xs
                     in (last firsts) : shuffle' is (init firsts ++ rest)

chunksOf :: Int -> [a] -> [[a]]
chunksOf n [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

query :: Read a => String -> IO a
query s = do
    putStrLn s
    l <- fmap readMaybe getLine
    case l of
        Just x -> return x
        Nothing -> query s

remove :: (a -> Bool) -> [a] -> (a, [a])
remove pred xs = foldr f (undefined, []) xs
    where f c (old, cs) = if pred c then (c, cs) else (old, c : cs)

filterMap :: (a -> Bool) -> (a -> b) -> [a] -> [b]
filterMap pred f as = foldr g [] as
    where g a bs = if pred a then (f $! a) : bs else bs

--filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
--filterM _    []     = return []
--filterM pred (x:xs) = do
--    b <- pred x
--    if b then filterM pred xs >>= \l -> return $ x : l
--        else filterM pred xs

grouping :: Eq a => (b -> a) -> b -> b -> Bool
grouping f a b = f a == f b

-- handy little string type class that takes care of string
-- conversion
class Stringy a where
    toString :: a -> String
    fromString :: String -> a

instance Stringy B.ByteString where
    toString = B.unpack
    fromString = B.pack

instance Stringy T.Text where
    toString = T.unpack
    fromString = T.pack
