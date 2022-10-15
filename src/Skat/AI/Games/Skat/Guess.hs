{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE BangPatterns #-}

module Skat.AI.Games.Skat.Guess where

import GHC.Generics (Generic, Generic1) 
import Data.Ord
import Data.Monoid ((<>))
import Data.List
import Data.Set (Set)
import qualified Data.Set as S
import Control.Monad.State
import Control.Monad.Reader
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.List (delete)
import Data.Bits
import Debug.Trace

import Skat
import Skat.AI.Base
import Skat.Utils
import Skat.Card
import Skat.Pile
import Skat.Player
import Skat.Player
import Control.Parallel.Strategies
import Control.DeepSeq

data Option = H Hand
            | Skt
              deriving (Show, Eq, Ord, Generic, NFData)

type Guess = Map Card (Set Option)

newGuess :: Guess
newGuess = newGuessWith allCards

newGuessWith :: [Card] -> Guess
newGuessWith cards = M.fromList l
    where l = map (\c -> (c, S.fromList [H Hand1, H Hand2, H Hand3, Skt])) cards

hasBeenPlayed :: Card -> Guess -> Guess
hasBeenPlayed card = M.delete card

has :: Hand -> [Card] -> Guess -> Guess
has hand cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = S.singleton (H hand)
            | otherwise      = hands

hasOnly :: Hand -> [Card] -> Guess -> Guess
hasOnly hand cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = S.singleton (H hand)
            | otherwise      = S.delete (H hand) hands

hasOnly_ :: Option -> [Card] -> Guess -> Guess
hasOnly_ option cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = S.singleton option
            | otherwise      = S.delete option hands

hasNoLonger :: Trump -> Hand -> TurnColour -> Guess -> Guess
hasNoLonger trump hand effCol = M.mapWithKey f
    where f card hands
            | effectiveColour trump card == effCol && (H hand) `S.member` hands =
                S.filter (/=H hand) hands
            | otherwise = hands

isSkat :: [Card] -> Guess -> Guess
isSkat cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = S.singleton Skt
            | otherwise      = if length cs == 2 then S.delete Skt hands else hands

choosen1 :: Int -> [a] -> [[a]]
choosen1 !n !cs = map f (filter ((==n) . popCount) [0..(m-1)])
    where m = 2^(length cs) :: Int
          f !i = collect $! filter (< length cs) $! getSetBits i
          collect !idx = map (cs!!) $! idx

getSetBits :: Int -> [Int]
getSetBits !a = filter (\i -> 2^i .&. a /= 0) [0..a]
{-# INLINE getSetBits #-}

choosen2 :: Int -> [a] -> [[a]]
choosen2 !n !cs = map f (filter ((==n) . popCount) [0..(m-1)])
    where m = 2^(length cs) :: Int
          f !i = filterMap (g i) fst $! zip cs [0..]
          g !i (c, k) = 2^k .&. i /= 0

choosen = choosen2

smplguess :: Guess
smplguess = Hand1 `hasOnly` [(Card Seven Diamonds)..(Card Eight Hearts)] $! newGuess

distributions2 :: Guess -> (Int, Int, Int, Int) -> [Distribution]
distributions2 !guess1 !(n1, n2, n3, nskt) = do
    let h1cards = M.keys $!! M.filter (H Hand1 `elem`) guess1
    hand1 <- choosen 10 h1cards
    let guess2 = Hand1 `hasOnly` hand1 $! guess1
        h2cards = M.keys $!! M.filter (H Hand2 `elem`) guess2
    hand2 <- choosen 10 h2cards
    let guess3 = Hand2 `hasOnly` hand2 $! guess2
        h3cards = M.keys $!! M.filter (H Hand3 `elem`) guess3
        x = choosen 10 $!! h3cards
    hand3 <- x
    --let guess4 = Hand3 `hasOnly` hand3 $! guess3
    --    sktcards = M.keys $!! M.filter (Skt `elem`) guess4
    --skt <- choosen (2 + nskt) sktcards
    return (hand1, hand2, hand3, [])--, skt)

carddist :: Option -> Int -> Guess -> [[Card]]
carddist option n guess = choosen n options
    where options = M.keys $ M.filter (option `S.member`) guess

carddistS :: Option -> Int -> StateT Guess [] [Card]
carddistS option n = do
    guess <- get
    sels <- lift $ carddist option n guess
    put $ option `hasOnly_` sels $ guess
    return sels

distributions3 :: Guess -> (Int, Int, Int, Int) -> [Distribution]
distributions3 guess (n1, n2, n3, n4) = (flip evalStateT) guess $ do
    hand1 <- carddistS (H Hand1) (cardsPerHand + n1)
    hand2 <- carddistS (H Hand2) (cardsPerHand + n2)
    hand3 <- carddistS (H Hand3) (cardsPerHand + n3)
    skt   <- carddistS Skt       (2 + n4)
    return (hand1, hand2, hand3, skt)
  where cardsPerHand = (length guess-2-n1-n2-n3) `div` 3

randomChoice :: (MonadRandom m, Monad m) => Set Option -> StateT (Int, Int, Int, Int) m Option
randomChoice options = do
    --when (null options) $ error "randomChoice: options are empty"
    (n1, n2, n3, n4) <- get
    let g (H Hand1) = n1 > 0
        g (H Hand2) = n2 > 0
        g (H Hand3) = n3 > 0
        g Skt       = n4 > 0
        opts = S.toList $ S.filter g options
    --when (null opts) $ error "randomChoice: after filtering options are empty"
    option <-  lift $ chooser opts
    let (n1', n2', n3', n4') = case option of
            H Hand1 -> (n1-1, n2, n3, n4)
            H Hand2 -> (n1, n2-1, n3, n4)
            H Hand3 -> (n1, n2, n3-1, n4)
            Skt     -> (n1, n2, n3, n4-1)
    put (n1', n2', n3', n4')
    return option

randomGuess :: (MonadRandom m, Monad m) => Guess -> (Int, Int, Int, Int) -> m Guess
randomGuess guess (n1, n2, n3, n4) = (flip evalStateT) ( cardsPerHand + n1
                                                       , cardsPerHand + n2
                                                       , cardsPerHand + n3
                                                       , 2 + n4
                                                       ) $ do
    foldM helper guess (M.keys guess)
  where cardsPerHand = (length guess-2-n1-n2-n3) `div` 3
        helper g card = do
            let opts = M.findWithDefault (error "findWithDefault") card g
            o <- randomChoice opts
            pure $ M.insert card (S.singleton o) g
        
randomDistr :: (MonadRandom m, Monad m) => Guess -> (Int, Int, Int, Int) -> m Distribution
randomDistr guess (n1, n2, n3, n4) = (flip evalStateT) ( cardsPerHand + n1
                                                       , cardsPerHand + n2
                                                       , cardsPerHand + n3
                                                       , 2 + n4
                                                       ) $ do
    randomGuess <- foldM helper guess (M.keys guess)
    let [d] = distributions randomGuess (n1, n2, n3, n4)
    pure d
  where cardsPerHand = (length guess-2-n1-n2-n3) `div` 3
        helper g card = do
            let opts = M.findWithDefault (error "findWithDefault") card g
            o <- randomChoice opts
            pure $ M.insert card (S.singleton o) g
{-
distributions1 :: Guess -> (Int, Int, Int, Int) -> [Distribution]
distributions1 guess nos =
        helper (sortBy compareGuess $ M.toList guess) nos
        `using` parList rdeepseq
    where helper []           _ = []
          helper ((c, hs):[]) ns = map fst (distr c hs ns)
          helper ((c, hs):gs) ns =
                let dsWithNs = distr c hs ns
                    go (d, ns') = map (d <>) (helper gs ns')
                in concatMap go dsWithNs
          distr card hands (n1, n2, n3, n4) =
                let f card (H Hand1) =
                        (([card], [], [], []), (n1+1, n2, n3, n4))
                    f card (H Hand2) =
                        (([], [card], [], []), (n1, n2+1, n3, n4))
                    f card (H Hand3) =
                        (([], [], [card], []), (n1, n2, n3+1, n4))
                    f card Skt =
                        (([], [], [], [card]), (n1, n2, n3, n4+1))
                    isOk (H Hand1) = n1 < cardsPerHand
                    isOk (H Hand2) = n2 < cardsPerHand
                    isOk (H Hand3) = n3 < cardsPerHand
                    isOk Skt       = n4 < 2
                in filterMap isOk (f card) hands
          cardsPerHand = (length guess - 2) `div` 3
-}

distributions = distributions3

type Distribution = ([Card], [Card], [Card], [Card])

compareGuess :: (Card, [Option]) -> (Card, [Option]) -> Ordering
compareGuess (c1, ops1) (c2, ops2)
    | length ops1 == 1 = LT
    | length ops2 == 1 = GT
    | c1 > c2 = LT
    | c1 < c2 = GT

toPiles :: [CardS Played] -> Distribution -> Piles
toPiles table (h1, h2, h3, skt) = makePiles h1 h2 h3 table skt

updatePiles :: Distribution -> Piles -> Piles
updatePiles (h1, h2, h3, skt) piles = piles { _hand1 = fmap (putAt $ P Hand1) h1
                                            , _hand2 = fmap (putAt $ P Hand2) h2
                                            , _hand3 = fmap (putAt $ P Hand3) h3
                                            , _skat  = fmap (putAt S) skt }
