{-# LANGUAGE ScopedTypeVariables #-}

module Skat.Utils where

import Control.Monad.State
import Control.Monad.Trans.Maybe

import System.Random
import Text.Read hiding (get, lift)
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

indexOf :: Eq a => [a] -> a -> Maybe Int
indexOf [] _ = Nothing
indexOf (x:xs) item
    | x == item = Just 0
    | otherwise = (1+) <$> xs `indexOf` item

type Generator c = MaybeT (State [c])

pop :: Generator c c
pop = do
    cs <- get
    if null cs then mzero else put (tail cs) >> return (head cs)

isEmpty :: Generator c Bool
isEmpty = get >>= return . null

takeG :: Int -> Generator c [c]
takeG n = do
    cs <- lift get
    if length cs >= n
        then do
            put (drop n cs)
            return (take n cs)
        else mzero

-- forall is needed to allow scoped type variables
safeToEnum :: forall a. (Enum a, Bounded a) => Int -> Maybe a
safeToEnum n
    | maxN < n || minN > n = Nothing
    | otherwise            = Just $ toEnum n
  where maxN = fromEnum (maxBound :: a)
        minN = fromEnum (minBound :: a)

updateAt :: Int -> [a] -> a -> [a]
updateAt n xs y = map f $ zip [0..] xs
    where f (i, x) = if i == n then y else x
