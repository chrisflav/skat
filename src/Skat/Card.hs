{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE BangPatterns #-}

module Skat.Card where

import GHC.Generics (Generic, Generic1) 
import Data.List
import Data.Foldable (Foldable)
import qualified Data.Foldable as F
import qualified Data.Set as S
import Data.Aeson
import System.Random (newStdGen, StdGen)
import Control.DeepSeq

import Skat.Utils

class HasCard c where
    toCard :: c -> Card

class Countable a b where
    count :: a -> b

data Type = Seven
          | Eight
          | Nine
          | Queen
          | King
          | Ten
          | Ace
          | Jack
            deriving (Eq, Ord, Show, Enum, Read, Bounded, Generic, NFData, ToJSON)

data NullType = NSeven
              | NEight
              | NNine
              | NTen
              | NJack
              | NQueen
              | NKing
              | NAce
                deriving (Eq, Ord, Show, Enum, Read, Bounded)

instance Countable Type Int where
    count Ace   = 11
    count Ten   = 10
    count King  = 4
    count Queen = 3
    count Jack  = 2
    count _     = 0

data Colour = Diamonds
            | Hearts
            | Spades
            | Clubs
              deriving (Eq, Ord, Show, Enum, Read, Bounded, Generic, NFData, ToJSON)

data Trump = TrumpColour Colour
           | Jacks
           | None
             deriving (Show, Eq)

data TurnColour = TurnColour Colour
                | Trump
                  deriving (Show, Eq)

data Card = Card !Type !Colour
            deriving (Eq, Show, Ord, Read, Bounded, Generic, ToJSONKey)

getType :: Card -> Type
getType (Card t _) = t

getColour :: Card -> Colour
getColour (Card _ c) = c

instance HasCard Card where
    toCard = id

instance ToJSON Card where
    toJSON (Card t c) =
        object ["type" .= show t, "colour" .= show c]

instance FromJSON Card where
    parseJSON = withObject "Card" $ \v -> do
        t <- v .: "type"
        c <- v .: "colour"
        return $ Card (read t) (read c)

getID :: HasCard c => c -> Int
getID card = let t = getType $ toCard card in case t of
    Seven -> 0
    Eight -> 0
    Nine -> 0
    Queen -> 2
    King -> 4
    Ten -> 8
    Ace -> 16
    Jack -> 32

instance Enum Card where
    fromEnum (Card tp col) = fromEnum col * 8 + fromEnum tp
    toEnum n = Card tp col
        where col = toEnum (n `div` 8)
              tp = toEnum (n `mod` 8)

instance Countable Card Int where
    count (Card t _) = count t

instance Foldable t => Countable (t Card) Int where
    count = foldl' f 0
        where f acc c = count c + acc

instance Countable (S.Set Card) Int where
    count = S.foldl' f 0
        where f acc card = count card + acc

instance NFData Card where
    rnf (Card t c) = t `seq` c `seq` ()

base64table :: [Char]
base64table = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

class Serialize c a where
    serialize :: a -> c
    deserialize :: c -> Maybe a

instance Serialize Char Card where
    serialize card = base64table !! fromEnum card
    deserialize char = base64table `indexOf` char >>= safeToEnum 

equals :: TurnColour -> Maybe TurnColour -> Bool
equals col (Just x) = col == x
equals col Nothing = True

isTrump :: HasCard c => Trump -> c -> Bool
isTrump None crd = False
isTrump Jacks crd = getType (toCard crd) == Jack
isTrump (TrumpColour trumpCol) crd
    | getType (toCard crd) == Jack = True
    | otherwise = getColour (toCard crd) == trumpCol

effectiveColour :: HasCard c => Trump -> c -> TurnColour
effectiveColour trump card
    | isTrump trump card = Trump
    | otherwise          = TurnColour $ getColour (toCard card)

isAllowed :: (Foldable t, HasCard c1, HasCard c2) => Trump -> Maybe TurnColour -> t c1 -> c2 -> Bool
isAllowed trump turnCol cs crd =
    if col `equals` turnCol
        then True
        else not $ F.any (\ca -> effectiveColour trump ca `equals` turnCol && toCard ca /= toCard crd) cs
  where col = effectiveColour trump (toCard crd)

compareCards :: Trump
             -> Maybe TurnColour
             -> Card
             -> Card
             -> Ordering
compareCards _ _ (Card Jack col1) (Card Jack col2) = compare col1 col2
compareCards trump turnCol c1@(Card tp1 col1) c2@(Card tp2 col2) =
    case (trp1, trp2) of
        (True, True) -> compare tp1 tp2
        (False, False) -> case ( effectiveColour trump c1 `equals` turnCol
                               , effectiveColour trump c2 `equals` turnCol ) of
                            (True, True) -> compareTypes trump tp1 tp2
                            (True, False) -> GT
                            (False, True) -> LT
                            _             -> EQ
        _ -> compare trp1 trp2
  where trp1 = isTrump trump c1
        trp2 = isTrump trump c2

compareRender :: Trump -> Card -> Card -> Ordering
compareRender trump c1@(Card tp1 col1) c2@(Card tp2 col2) =
    case (trp1, trp2) of
        (True, True) -> case compare tp1 tp2 of
            EQ -> compare col1 col2
            v  -> v
        (False, False) -> case compare col1 col2 of
                            EQ -> compareTypes trump tp1 tp2
                            v  -> v
        _ -> compare trp1 trp2
  where trp1 = isTrump trump c1
        trp2 = isTrump trump c2

compareTypes :: Trump
             -> Type
             -> Type
             -> Ordering
compareTypes None tp1 tp2 = compare (toNullType tp1) (toNullType tp2)
    where toNullType Seven = NSeven
          toNullType Eight = NEight
          toNullType Nine = NNine
          toNullType Ten = NTen
          toNullType Jack = NJack
          toNullType Queen = NQueen
          toNullType King = NKing
          toNullType Ace = NAce
compareTypes _ tp1 tp2 = compare tp1 tp2

-- | ascending sort of cards, depending on turn colour
sortCards :: HasCard c => Trump -> Maybe TurnColour -> [c] -> [c]
sortCards trump turnCol cs = sortBy f cs
    where f c1 c2 = compareCards trump turnCol (toCard c1) (toCard c2)

-- | descending sort of cards, independent of turn colour
sortRender :: HasCard c => Trump -> [c] -> [c]
sortRender trump cs = sortBy f cs
    -- note: reversed order of c1 and c2 to get a descending sort
    where f c1 c2 = compareRender trump (toCard c2) (toCard c1)

highestCard :: HasCard c => Trump -> Maybe TurnColour -> [c] -> c
highestCard trump turnCol cs = maximumBy f cs
    where f c1 c2 = compareCards trump turnCol (toCard c1) (toCard c2)

shuffleCards :: IO [Card]
shuffleCards = do
    gen <- newStdGen
    return $ shuffle gen allCards

shuffleCardsWithGen :: StdGen -> [Card]
shuffleCardsWithGen gen = shuffle gen allCards

-- TESTING VARS

c1 :: Card
c1 = Card Jack Spades

c2 :: Card
c2 = Card Ace Diamonds

c3 :: Card
c3 = Card Queen Diamonds

c4 :: Card
c4 = Card Queen Hearts

c5 :: Card
c5 = Card Jack Clubs

h1 :: [Card]
h1 = [c1,c2,c3,c4,c5]

allCards :: [Card]
allCards = [ Card t c | t <- tps, c <- cols ]
    where tps = [Seven .. Jack]
          cols = [Diamonds .. Clubs]
