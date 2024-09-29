{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TupleSections #-}

module Skat.AI.Base where

import Data.Set (Set)
import qualified Data.Set as S
import System.Random (Random)
import qualified System.Random as Rand
import Control.Monad.State
import Control.Exception (assert)
import Control.Monad.Fail
import Data.Ord
import Text.Read (readMaybe)
import Data.List (maximumBy, sortBy)
import Debug.Trace

class (Ord v, Eq v) => Value v where
    invert :: v -> v
    win :: v
    loss :: v
    tie :: v
    tonum :: v -> Float
    tonum v
      | v == win  = 1.0
      | v == loss = 0.0
      | v == tie  = 0.5

class Player p where
    maxing :: p -> Bool

class (Traversable l, Monad m, Value v, Player p, Eq t) => MonadGame t l v p m | m -> t, m -> p, m -> v, m -> l where
    currentPlayer :: m p
    turns :: m (l t)
    play :: t -> m ()
    simulate :: t -> m a -> m a
    evaluate :: m v
    over :: m Bool

class (MonadIO m, Show t, Show v, Show p, MonadGame t l v p m) => PlayableGame t l v p m | m -> t, m -> p, m -> v where
    showTurns :: m ()
    showBoard :: m ()
    askTurn :: m (Maybe t)
    showTurn :: t -> m ()
    winner :: m (Maybe p)

class Choose t m | m -> t where 
    choose :: m t

class Monad m => MonadRandom m where
    random :: Random a => m a
    randomR :: Random a => (a, a) -> m a
    chooser :: [a] -> m a
    chooser [] = error "chooser: empty list"
    chooser os = (os!!) <$> randomR (0, length os - 1)
    chooserS :: Set a -> m a
    chooserS set
        | S.null set = error "chooserS: empty set"
        | otherwise  = (`S.elemAt` set) <$> randomR (0, S.size set - 1)

instance MonadRandom IO where
    random = Rand.randomIO
    randomR = Rand.randomRIO

instance MonadRandom (State Rand.StdGen) where
    random = do
        gen <- get
        let (a, gen') = Rand.random gen
        put gen'
        return a
    randomR bds = do
        gen <- get
        let (a, gen') = Rand.randomR bds gen
        put gen'
        return a
