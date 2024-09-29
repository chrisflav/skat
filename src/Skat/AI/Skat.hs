{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}

module Skat.AI.Skat where

import Data.String
import System.IO
import GHC.Generics
import Control.Monad.State
import Control.Exception (assert)
import Control.Monad.Fail
import Control.Monad.Writer
import Data.Ord
import Data.Aeson hiding (Value)
import Text.Read (readMaybe)
import Data.List (maximumBy, sortBy)
import Debug.Trace
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified System.Random as Rand
import qualified Data.ByteString.Lazy.Char8 as BS8

import System.IO.Unsafe

import qualified Skat as S
import qualified Skat.Card as S
import qualified Skat.Utils as S
import qualified Skat.AI.Stupid as S
import qualified Skat.Operations as S
import qualified Skat.Pile as S
import qualified Skat.Player as P hiding (trumpColour)
import qualified Skat.Render as S
import qualified Skat.Bidding as S
import Skat.AI.Base hiding (playCLI, Choose(..))
import Skat.AI.MonteCarlo
import Skat.AI.Games.Skat.Guess

instance Player P.PL where
    maxing p = P.team p == S.Team

instance Player Bool where
    maxing = id

instance Value Float where
    invert = (1-)
    win = undefined
    loss = undefined
    tie = undefined
    tonum = id

instance P.MonadPlayer (StateT S.SkatEnv (Writer [S.Trick])) where
    trump = S.getTrump <$> P.game
    turnColour = gets S.turnColour
    showSkat p = case P.team p of
        S.Single -> fmap (Just . S.skatCards) $ gets S.piles
        S.Team -> return Nothing
    singlePlayer = gets S.skatSinglePlayer
    game = gets S.skatGame

data SkatState = SkatState { skatEnv :: S.SkatEnv
                           , self :: S.Hand
                           , guess :: Guess
                           }
                 deriving (Show, Generic)

instance ToJSON SkatState where
    toJSON state = object [ "guess" .= toJSON (guess state)
                          , "table" .= toJSON (S.tableCards $ S.piles $ skatEnv state)
                          , "won_single" .= toJSON (S.wonCards S.Single $ S.piles $ skatEnv state)
                          , "won_team" .= toJSON (S.wonCards S.Team $ S.piles $ skatEnv state)
                          ]

instance Draw SkatState where
    draw = show . S.tableCards . S.piles . skatEnv

instance PlayableGame (S.CardS S.Owner) [] Float P.PL S.Skat where
    showBoard = do
        liftIO $ putStrLn ""
        table <- S.getp S.tableCards
        liftIO $ putStr "Table: "
        liftIO $ print table
    showTurns = do
        cards <- turns
        player <- currentPlayer
        liftIO $ print player
        liftIO $ S.render cards
    winner = do
        piles <- gets S.piles
        pls <- gets S.players
        let res = S.count piles :: (Int, Int)
            winnerTeam = trace (show res) $ if fst res > snd res then S.Single else S.Team
            winners = filter ((==winnerTeam) . P.team) (P.playersToList pls)
        return $ Just $ head winners
    askTurn = do
        cards <- turns
        let sorted = cards
        input <- liftIO getLine
        case readMaybe input of
            Just n -> if n >= 0 && n < length sorted then return $ Just (sorted !! n)
                else return Nothing
            Nothing -> return Nothing
    showTurn card = do
        player <- currentPlayer
        liftIO $ putStrLn $ show player ++ " plays " ++ show card

instance MonadGame (S.CardS S.Owner) [] Float P.PL S.Skat where
    currentPlayer = do
        hand <- gets S.currentHand
        pls <- gets S.players
        return $! P.player pls hand
    turns = S.allowedCards
        --player <- currentPlayer
        --trCol <- gets S.trumpColour
        --return $! if maxing player
        --    then sortBy (optimalTeam trCol) cards
        --    else sortBy (optimalSingle trCol) cards
    play = S.play_
    simulate card action = do
        --oldCurrent <- gets S.currentHand
        --oldTurnCol <- gets S.turnColour
        backup <- get
        play card
        --oldWinner <- currentPlayer
        res <- action
        --S.undo_ card oldCurrent oldTurnCol (P.team oldWinner)
        put backup
        return $! res
    over = ((==0) . length) <$!> S.allowedCards
    evaluate = do
        player <- currentPlayer
        piles <- gets S.piles
        let (sgl, tm) = S.count piles :: (Int, Int)
        return $! fromIntegral (if maxing player then tm - sgl else sgl - tm)

data Turn = Turn { turnStartingEnv :: S.SkatEnv
                 , turnCard :: S.Card }
            deriving Show

instance ToJSON Turn where
    toJSON turn = object [ "turn_card" .= turnCard turn ]

instance Draw Turn where
    draw = show . turnCard

instance HasGameState Turn Bool Float SkatState where
    current s =
        let curhand = S.currentHand $ skatEnv s
            sglhand = S.skatSinglePlayer $ skatEnv s
        in sglhand == curhand
    monteevaluate s = let (sgl, tm) = ev S.countGame (skatEnv s)
        in if sgl > tm then 1.0 else 0.0 --fromIntegral sgl / (fromIntegral $ sgl + tm)
    execute turn state =
        let tbl = ev (S.getp S.tableCards) env
            curhand = S.currentHand env
            trpCol :: S.Trump
            trpCol = ev (S.getTrump <$> gets S.skatGame) env
            turnCol = ev (gets S.turnColour) env
            observed = observe trpCol turnCol (card':tbl) (guess state)
            guess' = card `hasBeenPlayed` observed
            card' = S.CardS card (S.P curhand)
            newEnv = ex (S.play_ card) env
        in  state { skatEnv = newEnv
                  , guess = guess'
                  }
      where env = turnStartingEnv turn
            card = turnCard turn
    moves s
        | S.currentHand env == self s =
            let options = fmap S.toCard $ ev S.allowedCards env
            in fmap (Turn env) options
        | otherwise =
            let currentPiles = ev (gets S.piles) env
                table = S.tableCards currentPiles
                n1 = length $ filter ((S.P S.Hand1==) . S.getPile) table
                n2 = length $ filter ((S.P S.Hand2==) . S.getPile) table
                n3 = length $ filter ((S.P S.Hand3==) . S.getPile) table
                ns = (-n1, -n2, -n3, 0)
                possibleDistrs = distributions (guess s) ns
                piless = fmap ((flip updatePiles) currentPiles) possibleDistrs
            in do
                piles <- piless
                let newEnv = env { S.piles = piles }
                card <- ev S.allowedCards newEnv
                pure $ Turn newEnv (S.toCard card)
      where env = skatEnv s
    simulate s
        | Map.size (guess s) <= 2 = pure $ monteevaluate s
        | otherwise = do
            let currentPiles = ev (gets S.piles) env
                table = S.tableCards currentPiles
                n1 = length $ filter ((S.P S.Hand1==) . S.getPile) table
                n2 = length $ filter ((S.P S.Hand2==) . S.getPile) table
                n3 = length $ filter ((S.P S.Hand3==) . S.getPile) table
                ns = (-n1, -n2, -n3, 0)
            d <- randomDistr (guess s) ns
            let newEnv = env { S.piles = updatePiles d (S.piles env) }
                cards = ev S.allowedCards newEnv
            card <- chooser cards
            let newState = execute (Turn newEnv (S.toCard card)) s
            Skat.AI.MonteCarlo.simulate newState
      where env = skatEnv s

ev :: StateT S.SkatEnv (Writer [S.Trick]) a -> S.SkatEnv -> a
ev action = fst . runWriter . evalStateT action
ev2 = flip ev
ex :: StateT S.SkatEnv (Writer [S.Trick]) a -> S.SkatEnv -> S.SkatEnv
ex action = fst . runWriter . execStateT action
ex2 = flip ex

playCLI :: Int -> StateT SkatState S.Skat ()
playCLI n = do
    gameOver <- lift over
    if gameOver
        then lift announceWinner
        else do
            current <- (lift currentPlayer) :: StateT SkatState S.Skat (P.PL)
            self <- gets self
            --let current = False
            if P.hand current == self then do
                liftIO $ putStrLn "iterating"
                s <- get
                let tree = Leaf s False (0, 0)
                    l = length $ guess s
                    depth
                      | l >= 26   = 15
                      | l >= 20   = 100
                      | l >= 14   = 2000
                      | otherwise = 5000
                    t = runmonte n (foldM (\tree _ -> montecarlo tree) tree [1..depth])
                    newstate = bestmove t
                    json :: String
                    json = BS8.unpack $ encode t
                liftIO $ print newstate
                --liftIO $ withFile "tree.json" WriteMode $ \handle ->
                --    hPutStrLn handle json
                --liftIO $ putStrLn $ visualise t
                put newstate
                lift (put $ skatEnv newstate)
            else do
                liftIO $ putStrLn "new turn"
                lift $ showBoard
                t <- lift readTurn
                lift $ play t
                s <- get
                env <- lift get
                let guess' = (S.toCard t) `hasBeenPlayed` (guess s)
                observed <- lift $ observeS guess'
                let s' = s { skatEnv = env
                           , guess = observed
                           }
                put s'
            {-
            showBoard
            liftIO $ getLine
            -}
            --playCLI n
   where
      --readTurn :: (MonadFail m, Read t, PlayableGame t l v p m) => m t
      readTurn :: S.Skat (S.CardS S.Owner)
      readTurn = do
        v <- evaluate :: S.Skat Float
        options <- (turns :: S.Skat [S.CardS S.Owner])
        showTurns
        liftIO $ putStr "> "
        mayTurn <- askTurn
        case mayTurn of
            Just val -> if val `elem` options then return val else readTurn
            Nothing -> readTurn
      announceWinner :: S.Skat ()
      announceWinner = do
        showBoard
        win <- (winner :: S.Skat (Maybe P.PL))
        liftIO $ putStrLn $ show win ++ " wins the game!"

initSkatEnv :: Int -> S.SkatEnv
initSkatEnv n =
    let gen = Rand.mkStdGen n
        --cards = S.shuffle gen S.allCards
        --piles = S.distribute cards
        piles = S.cardDistr9
        players = P.Players
            (P.PL $ S.Stupid S.Single S.Hand1)
            (P.PL $ S.Stupid S.Team S.Hand2)
            (P.PL $ S.Stupid S.Team S.Hand3)
    in S.SkatEnv { S.piles = piles
                 , S.turnColour = Just (S.TurnColour S.Hearts)
                 , S.skatGame = S.Colour S.Spades S.Einfach
                 , S.players = players
                 , S.currentHand = S.Hand1
                 , S.skatSinglePlayer = S.Hand1
                 }

initSkatState :: SkatState
initSkatState =
    let env = initSkatEnv 42
        ownCards = S.handCards S.Hand1 $ S.piles env
        sktCards = S.skatCards $ S.piles env
        tblCards = fmap S.toCard $ S.tableCards $ S.piles env
        totalcards = fmap S.toCard $ S.fromPiles $ S.piles env
        guess = (\g -> foldr hasBeenPlayed g tblCards) . isSkat sktCards . (S.Hand1 `hasOnly` (fmap S.toCard ownCards)) $ newGuessWith totalcards
    in SkatState { skatEnv = env
                 , self = S.Hand1
                 , guess = guess
                 }

playSkat :: Int -> IO ()
playSkat n = let env = skatEnv initSkatState
    in void $ S.evalSkat ( (flip runStateT) initSkatState (playCLI n) ) env

skattree :: Tree Turn SkatState
skattree = Leaf initSkatState False (0,0)
