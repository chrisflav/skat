{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}

module Skat.Pile where

import Control.Monad.State
import Control.Monad.Trans.Maybe

import GHC.Generics
import Control.DeepSeq
import Prelude hiding (lookup)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import Data.Vector (Vector)
import Data.Foldable (toList, foldl', Foldable)
import Data.Maybe
import Data.Aeson
import Control.Exception
import Data.List (delete)
import Text.Read (readMaybe)
import Debug.Trace

import Skat.Card
import Skat.Utils

data Team = Team | Single
            deriving (Show, Eq, Ord, Enum, Read)

data CardS p = CardS { getCard :: Card
                     , getPile :: p }
               deriving (Eq, Ord, Read)

instance (Show p) => Show (CardS p) where
    show (CardS card pile) = show card ++ " from " ++ show pile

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
            deriving (Show, Eq, Ord, Read, Enum, Bounded, Generic, NFData, ToJSON)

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

instance Enum Owner where
    fromEnum (P hand) = fromEnum hand
    fromEnum S        = 3
    toEnum 0          = P Hand1
    toEnum 1          = P Hand2
    toEnum 2          = P Hand3
    toEnum 3          = S

instance Bounded Owner where
    maxBound = S
    minBound = P Hand1

instance ToJSON Owner where
    toJSON (P hand) = object ["owner" .= show hand]
    toJSON S        = object ["owner" .= ("skat" :: String) ]

instance Serialize String (CardS Owner) where
    serialize (CardS card owner) = show (fromEnum owner) ++ [serialize card]
    deserialize str = (flip evalState) str $ runMaybeT $ do
        owner <- pop >>= MaybeT . return . (>>= safeToEnum) . readMaybe . (:[])
        card <- pop >>= MaybeT . return . deserialize
        return $ CardS card owner

type Played = Owner -- TODO: remove

type Trick = (CardS Owner, CardS Owner, CardS Owner)

data Piles = Piles { _hand1 :: [CardS Owner]
                   , _hand2 :: [CardS Owner]
                   , _hand3 :: [CardS Owner]
                   , _table :: [CardS Owner]
                   , _wonSingle :: [CardS Owner]
                   , _wonTeam :: [CardS Owner]
                   , _skat :: [CardS Owner] }
             deriving (Show, Eq, Ord)

fromPiles :: Piles -> [CardS Owner]
fromPiles ps = _hand1 ps ++ _hand2 ps ++ _hand3 ps ++ _table ps ++ _wonSingle ps ++ _wonTeam ps ++ _skat ps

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

instance Serialize String Piles where
    serialize piles = sers (_hand1 piles) ++ sers (_hand2 piles) ++ sers (_hand3 piles)
            ++ sers (_skat piles)
        where sers cards = map (serialize . toCard) cards
    deserialize str = (flip evalState) str $ runMaybeT $ do
            hand1 <- takeG 10 >>= mapM deser
            hand2 <- takeG 10 >>= mapM deser
            hand3 <- takeG 10 >>= mapM deser
            skat <- takeG 2 >>= mapM deser
            return $ emptyPiles hand1 hand2 hand3 skat
        where deser char = MaybeT $ return $ deserialize char

instance Serialize String [Trick] where
    serialize []                    = ""
    serialize ((c1, c2, c3):tricks) = serialize c1 ++ serialize c2 ++ serialize c3
        ++ serialize tricks
    deserialize str = (flip evalState) str $ runMaybeT $ reverse <$> go []
        where go acc = do
                empty <- isEmpty
                if empty then return acc else do
                   card1 <- takeG 2 >>= MaybeT . return . deserialize
                   card2 <- takeG 2 >>= MaybeT . return . deserialize
                   card3 <- takeG 2 >>= MaybeT . return . deserialize
                   go ((card1, card2, card3):acc)

cardDistr :: Piles
cardDistr = emptyPiles hand1 hand2 hand3 skt
    where hand1 = [Card Ace Spades, Card Jack Diamonds, Card Jack Clubs, Card King Spades,
                   Card Nine Spades, Card Ace Diamonds, Card Queen Diamonds, Card Ten Clubs,
                   Card Eight Clubs, Card King Clubs]
          hand3 = [Card Jack Spades, Card Jack Hearts, Card Ten Spades, Card Ace Hearts, Card Ten Hearts,
                   Card Nine Hearts, Card Seven Clubs, Card Ace Clubs, Card King Diamonds,
                   Card Ten Diamonds]
          hand2 = [Card Eight Spades, Card Queen Spades, Card Seven Spades, Card Seven Diamonds,
                   Card Seven Hearts, Card Eight Hearts, Card Queen Hearts, Card King Hearts,
                   Card Nine Diamonds, Card Eight Diamonds]
          skt = [Card Nine Clubs, Card Queen Clubs]

cardDistr2 :: Piles
cardDistr2 = emptyPiles hand1 hand2 hand3 skt
    where hand3 = [Card Ace Spades, Card Eight Spades, Card Queen Diamonds, Card Ace Clubs]
          hand1 = [Card Jack Spades, Card Seven Spades, Card Ten Diamonds, Card Nine Spades]
          hand2 = [Card Ten Hearts, Card Eight Hearts, Card Ace Diamonds, Card King Clubs]
          skt = [Card Nine Clubs, Card Queen Clubs]

cardDistr3 :: Piles
cardDistr3 = emptyPiles hand1 hand2 hand3 skt
    where hand3 = [Card Ace Spades, Card Eight Spades, Card Ace Clubs]
          hand1 = [Card Jack Spades, Card Seven Spades, Card Nine Spades]
          hand2 = [Card Ten Hearts, Card Ace Hearts, Card Ten Clubs]
          skt = [Card Nine Clubs, Card Seven Clubs]

cardDistr4 :: Piles
cardDistr4 = makePiles hand1 hand2 hand3 tbl skt
    where hand3 = [Card Ace Spades]
          hand1 = [Card Jack Spades, Card Nine Spades]
          hand2 = [Card Eight Spades]
          skt = [Card Nine Clubs, Card Eight Clubs]
          tbl = [CardS (Card Ace Clubs) (P Hand3), CardS (Card King Clubs) (P Hand2)]

cardDistr5 :: Piles
cardDistr5 = makePiles hand1 hand2 hand3 tbl skt
    where hand3 = [Card Ace Spades]
          hand1 = []
          hand2 = []
          skt = [Card Nine Clubs, Card Queen Clubs]
          tbl = [CardS (Card Jack Spades) (P Hand1), CardS (Card Eight Spades) (P Hand2)]

cardDistr6 :: Piles
cardDistr6 = emptyPiles hand1 hand2 hand3 skt
    where hand1 = [Card Jack Diamonds, Card Jack Clubs, Card King Spades,
                   Card Nine Spades, Card Ace Diamonds, Card Queen Diamonds
                   ]
          hand3 = [Card Jack Spades, Card Ten Spades, Card Ace Hearts,
                   Card Ten Hearts, Card Nine Hearts, Card Seven Clubs
                   ]
          hand2 = [Card Queen Spades, Card Seven Spades, Card Seven Diamonds,
                   Card Seven Hearts, Card Eight Hearts, Card Queen Hearts
                   ]
          skt = [Card Nine Clubs, Card Queen Clubs]

cardDistr7 :: Piles
cardDistr7 = emptyPiles hand1 hand2 hand3 skt
    where hand3 = [Card Eight Spades, Card Ace Clubs]
          hand1 = [Card Seven Spades, Card Nine Spades]
          hand2 = [Card Ace Hearts, Card Ten Clubs]
          skt = [Card Nine Clubs, Card Seven Clubs]

cardDistr8 :: Piles
cardDistr8 = emptyPiles hand1 hand2 hand3 skt
    where hand3 = [Card Ace Spades, Card Ace Clubs]
          hand1 = [Card Jack Spades, Card Seven Spades]
          hand2 = [Card Eight Hearts, Card King Clubs]
          skt = [Card Nine Clubs, Card Seven Clubs]

cardDistr9 :: Piles
cardDistr9 = makePiles hand1 hand2 hand3 tbl skt
    where hand1 = [Card Ace Spades, Card Jack Diamonds, Card Jack Clubs, Card King Spades,
                   Card Nine Spades, Card Ace Diamonds, Card Queen Diamonds, Card Ten Clubs,
                   Card Eight Clubs]
          hand3 = [Card Jack Spades, Card Jack Hearts, Card Ten Spades, Card Ten Hearts,
                   Card Nine Hearts, Card Seven Clubs, Card King Diamonds,
                   Card Ten Diamonds]
          hand2 = [Card Eight Spades, Card Seven Spades, Card Seven Diamonds,
                   Card Seven Hearts, Card Eight Hearts, Card Queen Hearts,
                   Card Nine Diamonds, Card Eight Diamonds]
          skt = [Card Nine Clubs, Card Queen Clubs]
          tbl = [CardS (Card Ace Hearts) (P Hand3), CardS (Card King Hearts) (P Hand2)]
