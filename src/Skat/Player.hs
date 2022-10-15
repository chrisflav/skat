{-# LANGUAGE ExistentialQuantification #-}

module Skat.Player where

import Control.Monad.IO.Class

import Skat.Card
import Skat.Pile
import Skat.Bidding

class Monad m => MonadPlayer m where
    trump :: m Trump
    turnColour :: m (Maybe TurnColour)
    showSkat :: Player p => p -> m (Maybe [Card])
    singlePlayer :: m Hand
    game :: m Game

class (Monad m, MonadIO m, MonadPlayer m) => MonadPlayerOpen m where
    showPiles :: m (Piles)

class Player p where
    team :: p -> Team
    hand :: p -> Hand
    chooseCard :: (MonadIO m, HasCard d, HasCard c, MonadPlayer m)
               => p
               -> [CardS Played]
               -> [CardS Played]
               -> Maybe [d]
               -> [c]
               -> m (Card, p)
    onCardPlayed :: (MonadPlayer m, MonadIO m)
                 => p
                 -> CardS Played
                 -> m p
    onCardPlayed p _ = return p
    chooseCardOpen :: (MonadIO m, MonadPlayerOpen m)
                   => p
                   -> m Card
    chooseCardOpen p = do
        piles <- showPiles
        let table = tableCards piles
            fallen = played piles
            myCards = handCards (hand p) piles
        ouvert <- isOuvert <$> game
        mayOuvert <- if ouvert then Just <$> (singlePlayer >>= \hnd -> return $ handCards hnd piles)
            else return Nothing
        fst <$> chooseCard p table fallen mayOuvert myCards

data PL = forall p. (Show p, Player p) => PL p

instance Show PL where
    show (PL p) = show p

instance Player PL where
    team (PL p) = team p
    hand (PL p) = hand p
    chooseCard (PL p) table fallen mayOuvert hand = do
        (v, a) <- chooseCard p table fallen mayOuvert hand
        return $ (v, PL a)
    onCardPlayed (PL p) card = do
        v <- onCardPlayed p card
        return $ PL v
    chooseCardOpen (PL p) = chooseCardOpen p

data Players = Players PL PL PL
               deriving Show

player :: Players -> Hand -> PL
player (Players p _ _) Hand1 = p
player (Players _ p _) Hand2 = p
player (Players _ _ p) Hand3 = p

updatePlayer :: (Show p, Player p) => p -> Players -> Players
updatePlayer p (Players p1 p2 p3) = case hand p of
    Hand1 -> Players (PL p) p2 p3
    Hand2 -> Players p1 (PL p) p3
    Hand3 -> Players p1 p2 (PL p)

playersToList :: Players -> [PL]
playersToList (Players p1 p2 p3) = [p1, p2, p3]

getSinglePlayer :: Players -> Hand
getSinglePlayer (Players p1 p2 p3) = case (team p1, team p2, team p3) of
    (Single, _, _) -> Hand1
    (_, Single, _) -> Hand2
    _              -> Hand3
