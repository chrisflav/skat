{-# LANGUAGE FlexibleContexts #-}

module Skat.Operations (
    turn, turnGeneric, play, playOpen,
    play_, sortRender, undo_, gameOver,
    countGame
) where

import Control.Monad.State
import Control.Monad.Catch
import Control.Exception hiding (catch, bracketOnError)
import Control.Monad.Writer
import System.Random (newStdGen, randoms)
import Data.List
import Data.Ord
import qualified Data.Set as S

import Skat
import Skat.Card
import Skat.Pile
import Skat.Player (chooseCard, Players(..), Player(..), PL(..),
    updatePlayer, playersToList, player, MonadPlayer, getSinglePlayer, trump, game,
    singlePlayer)
import Skat.Utils (shuffle)
import Skat.Bidding

play_ :: (MonadWriter [Trick] m, MonadPlayer m, MonadState SkatEnv m, HasCard c) => c -> m ()
play_ card = do
    hand <- gets currentHand
    trCol <- trump
    modifyp $ playCard hand card
    table <- getp tableCards
    case length table of
        1 -> do modify (setCurrentHand $ next hand)
                modify $ setTurnColour (Just $ effectiveColour trCol $ head table)
        3 -> evaluateTable >>= modify . setCurrentHand
        _ -> modify (setCurrentHand $ next hand)

undo_ :: HasCard c => c -> Hand -> Maybe TurnColour -> Team -> Skat ()
undo_ card oldCurrent oldTurnCol oldWinner = do
    modify $ setCurrentHand oldCurrent
    modify $ setTurnColour oldTurnCol
    modifyp $ unplayCard oldCurrent (toCard card) oldWinner

turnGeneric :: (PL -> Skat Card)
            -> Int
            -> Skat (Int, Int)
turnGeneric playFunc depth = do
    n <- gets currentHand
    table <- getp tableCards
    ps <- gets players
    let p = player ps n
    trCol <- trump
    case length table of
        0 -> do
            catchAll
                (do
                    playFunc p
                    modify (setCurrentHand $ next n)
                    turnGeneric playFunc depth)
                (\_ -> countGame)
        1 -> do
            modify $ setTurnColour
                (Just $ effectiveColour trCol $ head table)
            catchAll
                (do
                    playFunc p
                    modify (setCurrentHand $ next n)
                    turnGeneric playFunc depth)
                (\_ -> countGame)
        2 -> do
            catchAll
                (do
                    playFunc p
                    modify (setCurrentHand $ next n)
                    turnGeneric playFunc depth)
                (\_ -> countGame)
        3 -> do
            w <- evaluateTable
            over <- gameOver
            if depth <= 1 || over
                then countGame
                else modify (setCurrentHand w) >> turnGeneric playFunc (depth - 1)

turn :: Skat (Int, Int)
turn = turnGeneric play 10

evaluateTable :: (MonadPlayer m, MonadState SkatEnv m, MonadWriter [Trick] m) => m Hand
evaluateTable = do
    trumpCol <- trump
    turnCol <- gets turnColour
    table <- getp tableCards
    ps <- gets players
    let winnerHand = uorigin $ getPile $ highestCard trumpCol turnCol table
        winner = player ps winnerHand
    modifyp $ cleanTable (team winner)
    modify $ setTurnColour Nothing
    tell [(table !! 2, table !! 1, table !! 0)]
    return $ hand winner

countGame :: (MonadState SkatEnv m) => m (Int, Int)
countGame = getp count

play :: (Show p, Player p) => p -> Skat Card
play p = do
    table <- getp tableCards
    turnCol <- gets turnColour
    trump <- trump
    cards <- getp $ handCards (hand p)
    fallen <- getp played
    ouvert <- isOuvert <$> game
    mayOuvert <- if ouvert then Just <$> (singlePlayer >>= getp . handCards)
        else return Nothing
    (card, p') <- chooseCard p table fallen mayOuvert cards
    modifyPlayers $ updatePlayer p'
    modifyp $ playCard (hand p) card
    ps <- fmap playersToList $ gets players
    table' <- getp tableCards
    ps' <- mapM (\p -> onCardPlayed p (head table')) ps
    mapM_ (modifyPlayers . updatePlayer) ps'
    return (toCard card)

playOpen :: (Show p, Player p) => p -> Skat Card
playOpen p = do
    --liftIO $ putStrLn $ show (hand p) ++ " playing open"
    card <- chooseCardOpen p
    modifyp $ playCard (hand p) card
    return card

gameOver :: (MonadPlayer m, MonadState SkatEnv m) => m Bool
gameOver = do
    tr <- trump
    case tr of
        None -> do
            singleLost <- gets piles >>= return . not . (Single `isSchwarz`)
            if singleLost then return True
            else gets currentHand >>= getp . handCards >>= return . null
        _ -> gets currentHand >>= getp . handCards >>= return . null
