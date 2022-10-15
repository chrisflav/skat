{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TupleSections #-}

module Skat.AI.Minmax (
    choose, playCLI
) where

import Control.Monad.State
import Control.Exception (assert)
import Control.Monad.Fail
import Data.Ord
import Text.Read (readMaybe)
import Data.List (maximumBy, sortBy)
import Debug.Trace

import qualified Skat as S
import qualified Skat.Card as S
import qualified Skat.Operations as S
import qualified Skat.Pile as S
import qualified Skat.Player as S hiding (trumpColour, turnColour)
import qualified Skat.Render as S
import Skat.AI.Base hiding (playCLI, Choose(..))
import Skat.AI.TicTacToe hiding (playCLI)
import Skat.AI.Skat hiding (playCLI)
--import TestEnvs (env3, shuffledEnv2)

debug :: Bool
debug = False
-- Skat implementation

potentialByType :: S.Type -> Int
potentialByType S.Ace = 11
potentialByType S.Jack = 10
potentialByType S.Ten = 4
potentialByType S.Seven = 7
potentialByType S.Eight = 7
potentialByType S.Nine = 7
potentialByType S.Queen = 5
potentialByType S.King = 5

optimalSingle :: S.Colour -> S.Card -> S.Card -> Ordering
optimalSingle trCol (S.Card t1 _) (S.Card t2 _) = (comparing potentialByType) t2 t1

optimalTeam :: S.Colour -> S.Card -> S.Card -> Ordering
optimalTeam trCol (S.Card t1 _) (S.Card t2 _) = (comparing potentialByType) t2 t1

minmax :: (MonadIO m, Show v, Show t, Show p, Value v, Eq t, Player p, MonadGame t l v p m)
       => Int
       -> t
       -> v
       -> v
       -> m (t, v)
minmax depth turn_ alpha beta = (flip evalStateT) (alpha, beta) $ do
    gameOver <- lift over
    -- if last step or game is over then evaluate situation
    if depth == 0 || gameOver then (turn_,) <$> lift evaluate
    else do
        -- generate a list of possible turns
        currentlyMaxing <- maxing <$> lift currentPlayer
        availableTurns <- lift turns
        (alpha, beta) <- get
        -- try every turn, StateT wraps current best turn and current max value
        (flip execStateT) (turn_, alpha) $ forM_ availableTurns $ \turn -> do
            currentMax <- gets snd
            -- beta cutoff
            unless (currentMax >= beta) $ do
                value <- lift $! lift $! simulate turn $! do
                    nextMaxing <- maxing <$!> currentPlayer
                    if nextMaxing /= currentlyMaxing
                        then (invert . snd) <$!> minmax (depth-1) turn (invert beta) (invert currentMax)
                        else snd <$!> minmax (depth-1) turn currentMax beta
                when (value > currentMax) (put (turn, value))

choose :: (MonadIO m, Show v, Show t, Show p, Value v, Eq t, Player p, MonadGame t l v p m)
       => Int
       -> m t
choose depth = fst <$> minmax depth (error "choose") loss win

playCLI :: (MonadFail m, Read t, PlayableGame t l v p m) => m ()
playCLI = do
    gameOver <- over
    if gameOver
        then announceWinner
        else do
            when debug showBoard
            current <- currentPlayer
            turn <- choose 10
            when debug $ showTurn turn
            play turn
            playCLI
   where
      readTurn :: (MonadFail m, Read t, PlayableGame t l v p m) => m t
      readTurn = do
        options <- turns
        showTurns
        liftIO $ putStr "> "
        mayTurn <- askTurn
        case mayTurn of
            Just val -> if val `elem` options then return val else readTurn
            Nothing -> readTurn
      announceWinner = do
        showBoard
        win <- winner
        liftIO $ putStrLn $ show win ++ " wins the game!"

playTicTacToe :: IO ()
playTicTacToe = void $ (flip runStateT) (GameState emptyBoard True) playCLI
