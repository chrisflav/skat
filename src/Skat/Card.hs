{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

module Skat.Card where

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
            deriving (Eq, Ord, Show, Enum, Read)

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
              deriving (Eq, Ord, Show, Enum, Read)

data Card = Card Type Colour
            deriving (Eq, Show, Ord, Read)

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

equals :: Colour -> Maybe Colour -> Bool
equals col (Just x) = col == x
equals col Nothing = True

isTrump :: HasCard c => Colour -> c -> Bool
isTrump trumpCol crd
    | getType (toCard crd) == Jack = True
    | otherwise = getColour (toCard crd) == trumpCol

effectiveColour :: HasCard c => Colour -> c -> Colour
effectiveColour trumpCol crd = if trump then trumpCol else getColour (toCard crd)
  where trump = isTrump trumpCol crd

isAllowed :: (Foldable t, HasCard c1, HasCard c2) => Colour -> Maybe Colour -> t c1 -> c2 -> Bool
isAllowed trumpCol turnCol cs crd =
    if col `equals` turnCol
        then True
        else not $ F.any (\ca -> effectiveColour trumpCol ca `equals` turnCol && toCard ca /= toCard crd) cs
  where col = effectiveColour trumpCol (toCard crd)

compareCards :: Colour
             -> Maybe Colour
             -> Card
             -> Card
             -> Ordering
compareCards _ _ (Card Jack col1) (Card Jack col2) = compare col1 col2
compareCards trumpCol turnCol c1@(Card tp1 col1) c2@(Card tp2 col2) =
    case (trp1, trp2) of
        (True, True) -> compare tp1 tp2
        (False, False) -> case compare (col1 `equals` turnCol)
                                       (col2 `equals` turnCol) of
                            EQ -> compare tp1 tp2
                            v -> v
        _ -> compare trp1 trp2
  where trp1 = isTrump trumpCol c1
        trp2 = isTrump trumpCol c2

sortCards :: HasCard c => Colour -> Maybe Colour -> [c] -> [c]
sortCards trumpCol turnCol cs = sortBy f cs
    where f c1 c2 = compareCards trumpCol turnCol (toCard c1) (toCard c2)

highestCard :: HasCard c => Colour -> Maybe Colour -> [c] -> c
highestCard trumpCol turnCol cs = maximumBy f cs
    where f c1 c2 = compareCards trumpCol turnCol (toCard c1) (toCard c2)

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
