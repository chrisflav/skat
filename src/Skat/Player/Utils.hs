module Skat.Player.Utils (
    isAllowed, isTrump
) where

import Skat.Player
import qualified Skat.Card as C
import Skat.Card (Card, HasCard(..))

isAllowed :: (HasCard c, MonadPlayer m) => [c] -> c -> m Bool
isAllowed hand card = do
    tr <- trump
    turnCol <- turnColour
    return $ C.isAllowed tr turnCol hand card

isTrump :: MonadPlayer m => Card -> m Bool
isTrump card = do
    tr <- trump
    return $ C.isTrump tr card
