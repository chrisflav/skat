{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}

module Skat where

import Control.Monad.State
import Control.Monad.Writer
import Control.Monad.Reader
import Data.List
import Data.Vector (Vector)

import Skat.Card
import Skat.Bidding
import Skat.Pile
import Skat.Player (Players)
import qualified Skat.Player as P

data SkatEnv = SkatEnv { piles :: Piles
                       , turnColour :: Maybe TurnColour
                       , skatGame :: Game
                       , players :: Players
                       , currentHand :: Hand
                       , skatSinglePlayer :: Hand }
               deriving Show

type Skat = StateT SkatEnv (WriterT [Trick] IO)

runSkat :: Skat a -> SkatEnv -> IO (a, SkatEnv, [Trick])
runSkat action env = do
    ((val, env'), tricks) <- runWriterT $ runStateT action env
    return (val, env', tricks)

evalSkat :: Skat a -> SkatEnv -> IO a
evalSkat action = (fmap fst) . runWriterT . evalStateT action

execSkat :: Skat a -> SkatEnv -> IO SkatEnv
execSkat action = (fmap fst) . runWriterT . execStateT action

instance P.MonadPlayer Skat where
    trump = getTrump <$> P.game
    turnColour = gets turnColour
    showSkat p = case P.team p of
        Single -> fmap (Just . skatCards) $ gets piles
        Team -> return Nothing
    singlePlayer = gets skatSinglePlayer
    game = gets skatGame

instance P.MonadPlayerOpen Skat where
    showPiles = gets piles

modifyp :: MonadState SkatEnv m => (Piles -> Piles) -> m ()
modifyp f = modify g
    where g env@(SkatEnv {piles}) = env { piles = f piles}

getp :: MonadState SkatEnv m => (Piles -> a) -> m a
getp f = gets piles >>= return . f

modifyPlayers :: MonadState SkatEnv m => (Players -> Players) -> m ()
modifyPlayers f = modify g
    where g env@(SkatEnv {players}) = env { players = f players }

setTurnColour :: Maybe TurnColour -> SkatEnv -> SkatEnv
setTurnColour col sk = sk { turnColour = col }

setCurrentHand :: Hand -> SkatEnv -> SkatEnv
setCurrentHand hand sk = sk { currentHand = hand }

mkSkatEnv :: Piles -> Maybe TurnColour -> Game -> Players -> Hand -> Hand -> SkatEnv
mkSkatEnv = SkatEnv

allowedCards :: (P.MonadPlayer m, MonadState SkatEnv m) => m [CardS Owner]
allowedCards = do
    curHand <- gets currentHand
    pls <- gets players
    turnCol <- P.turnColour
    trumpCol <- P.trump
    getp $ allowed curHand trumpCol turnCol
