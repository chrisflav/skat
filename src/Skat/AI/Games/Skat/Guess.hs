{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE BangPatterns #-}

module Skat.AI.Games.Skat.Guess where

import GHC.Generics (Generic, Generic1) 
import Data.Ord
import Data.Monoid ((<>))
import Data.List
import qualified Data.Set as S
import Control.Monad.State
import Control.Monad.Reader
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.List (delete)
import Data.Bits
import Debug.Trace

import Skat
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

type Guess = Map Card [Option]

newGuess :: Guess
newGuess = newGuessWith allCards

newGuessWith :: [Card] -> Guess
newGuessWith cards = M.fromList l
    where l = map (\c -> (c, [H Hand1, H Hand2, H Hand3, Skt])) cards

hasBeenPlayed :: Card -> Guess -> Guess
hasBeenPlayed card = M.delete card

has :: Hand -> [Card] -> Guess -> Guess
has hand cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = [H hand]
            | otherwise      = hands

hasOnly :: Hand -> [Card] -> Guess -> Guess
hasOnly hand cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = [H hand]
            | otherwise      = delete (H hand) hands

hasOnly_ :: Option -> [Card] -> Guess -> Guess
hasOnly_ option cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = [option]
            | otherwise      = h option hands
          h a b = delete a b

hasNoLonger :: Trump -> Hand -> TurnColour -> Guess -> Guess
hasNoLonger trump hand effCol = M.mapWithKey f
    where f card hands
            | effectiveColour trump card == effCol && (H hand) `elem` hands = filter (/=H hand) hands
            | otherwise = hands

isSkat :: [Card] -> Guess -> Guess
isSkat cs = M.mapWithKey f
    where f card hands
            | card `elem` cs = [Skt]
            | otherwise      = if length cs == 2 then delete Skt hands else hands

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
    where options = M.keys $ M.filter (option `elem`) guess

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
