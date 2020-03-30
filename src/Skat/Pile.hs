{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module Skat.Pile where

import Prelude hiding (lookup)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import Data.Vector (Vector)
import Data.Foldable (toList, foldl', Foldable)
import Data.Maybe
import Data.Aeson
import Control.Exception
import Data.List (delete)

import Skat.Card
import Skat.Utils

data Team = Team | Single
            deriving (Show, Eq, Ord, Enum, Read)

data CardS p = CardS { getCard :: Card
                     , getPile :: p }
               deriving (Show, Eq, Ord, Read)

instance HasCard (CardS p) where
    toCard = getCard

instance Countable (CardS p) Int where
    count = count . getCard

instance Foldable t => Countable (t (CardS p)) Int where
    count = foldl' f 0
        where f acc c = count c + acc

instance ToJSON p => ToJSON (CardS p) where
    toJSON (CardS card pile) =
        object ["card" .= card, "pile" .= pile]

data Hand = Hand1 | Hand2 | Hand3
            deriving (Show, Eq, Ord, Read)

toInt :: Hand -> Int
toInt Hand1 = 1
toInt Hand2 = 2
toInt Hand3 = 3

next :: Hand -> Hand
next Hand1 = Hand2
next Hand2 = Hand3
next Hand3 = Hand1

prev :: Hand -> Hand
prev Hand1 = Hand3
prev Hand2 = Hand1
prev Hand3 = Hand2

data Owner = P Hand | S
             deriving (Show, Eq, Ord, Read)

instance ToJSON Owner where
    toJSON (P hand) = object ["owner" .= show hand]
    toJSON S        = object ["owner" .= ("skat" :: String) ]

type Played = Owner -- TODO: remove

data Piles = Piles { _hand1 :: [CardS Owner]
                   , _hand2 :: [CardS Owner]
                   , _hand3 :: [CardS Owner]
                   , _table :: [CardS Owner]
                   , _wonSingle :: [CardS Owner]
                   , _wonTeam :: [CardS Owner]
                   , _skat :: [CardS Owner] }
             deriving (Show, Eq, Ord)

toTable :: Hand -> Card -> Piles -> Piles
toTable hand card ps = ps { _table = (CardS card (P hand)) : _table ps }

instance Countable Piles (Int, Int) where
    count ps = (sgl, tm)
        where sgl = count (skatCards ps) + count (wonCards Single ps)
              tm = count (wonCards Team ps)

played :: Piles -> [CardS Owner]
played ps = _wonSingle ps ++ _wonTeam ps ++ _table ps

origin :: Owner -> Maybe Hand
origin (P hand)   = Just hand
origin S          = Nothing

uorigin :: Owner -> Hand
uorigin owner = case origin owner of
    Just hand -> hand
    Nothing   -> error "has no origin"

removeFromHand :: Hand -> Card -> Piles -> Piles
removeFromHand Hand1 card ps = ps { _hand1 = delete (CardS card (P Hand1)) (_hand1 ps) }
removeFromHand Hand2 card ps = ps { _hand2 = delete (CardS card (P Hand2)) (_hand2 ps) }
removeFromHand Hand3 card ps = ps { _hand3 = delete (CardS card (P Hand3)) (_hand3 ps) }

addToHand :: Hand -> Card -> Piles -> Piles
addToHand Hand1 card ps = ps { _hand1 = (CardS card (P Hand1)) : (_hand1 ps) }
addToHand Hand2 card ps = ps { _hand2 = (CardS card (P Hand2)) : (_hand2 ps) }
addToHand Hand3 card ps = ps { _hand3 = (CardS card (P Hand3)) : (_hand3 ps) }

playCard :: HasCard c => Hand -> c -> Piles -> Piles
playCard hand card' ps = (removeFromHand hand card ps) { _table = (CardS card (P hand)) : _table ps }
    where card = toCard card'

moveToSkat :: HasCard c => Hand -> [c] -> Piles -> Maybe Piles
moveToSkat hand cards' piles
      | length cards' == 2 && all (`elem` possible) cards =
            Just $ updated { _skat = newSkat }
      | otherwise = Nothing
    where cards = map toCard cards'
          oldSkat = skatCards piles
          noLongerSkat = filter (not . (`elem` cards)) oldSkat
          possible = map toCard (handCards hand piles) ++ oldSkat
          newSkat = map (putAt S) cards
          removed = foldr (\card ps -> removeFromHand hand card ps) piles cards
          updated = foldr (\card ps -> addToHand hand card ps) removed noLongerSkat

unplayCard :: Hand -> Card -> Team -> Piles -> Piles
unplayCard hand card winner ps
    | null table = case winner of
        Team -> ps' { _table = tail $ take 3 (_wonTeam ps), _wonTeam = drop 3 (_wonTeam ps) }
        Single -> ps' { _table = tail $ take 3 (_wonSingle ps), _wonSingle = drop 3 (_wonSingle ps) }
    | otherwise = ps' { _table = tail (_table ps) }
  where ps' = addToHand hand card ps
        table = tableCards ps

wonCards :: Team -> Piles -> [CardS Owner]
wonCards Team = _wonTeam
wonCards Single = _wonSingle

cleanTable :: Team -> Piles -> Piles
cleanTable Team ps = ps { _table = [], _wonTeam = _table ps ++ _wonTeam ps }
cleanTable Single ps = ps { _table = [], _wonSingle = _table ps ++ _wonSingle ps }

tableCards :: Piles -> [CardS Owner]
tableCards = _table

handEmpty :: Hand -> Piles -> Bool
handEmpty Hand1 = null . _hand1
handEmpty Hand2 = null . _hand2
handEmpty Hand3 = null . _hand3

handCards :: Hand -> Piles -> [CardS Owner]
handCards Hand1 = _hand1
handCards Hand2 = _hand2
handCards Hand3 = _hand3

allowed :: Hand -> Trump -> Maybe TurnColour -> Piles -> [CardS Owner]
allowed hand trump turnCol ps
        | null sameColour = cards
        | otherwise = sameColour
    where cards = handCards hand ps
          sameColour = filter (\ca -> effectiveColour trump ca `equals` turnCol) cards

skatCards :: Piles -> [Card]
skatCards = map getCard . _skat

emptyPiles :: [Card] -> [Card] -> [Card] -> [Card] -> Piles
emptyPiles h1 h2 h3 skt = makePiles h1 h2 h3 [] skt

putAt :: p -> Card -> CardS p
putAt = flip CardS

makePiles :: [Card] -> [Card] -> [Card] -> [CardS Owner] -> [Card] -> Piles
makePiles h1 h2 h3 table skt = Piles h1' h2' h3' table [] [] skt'
    where h1' = map (putAt $ P Hand1) h1
          h2' = map (putAt $ P Hand2) h2
          h3' = map (putAt $ P Hand3) h3
          skt' = map (putAt S) skt

distribute :: [Card] -> Piles
distribute cards = emptyPiles hand1 hand2 hand3 skt
    where round1 = chunksOf 3 (take 9 cards)
          skt = take 2 $ drop 9 cards
          round2 = chunksOf 4 (take 12 $ drop 11 cards)
          round3 = chunksOf 3 (take 9 $ drop 23 cards)
          hand1 = concatMap (!! 0) [round1, round2, round3]
          hand2 = concatMap (!! 1) [round1, round2, round3]
          hand3 = concatMap (!! 2) [round1, round2, round3]
