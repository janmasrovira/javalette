module Extra where

import           Data.Map                       (Map)
import qualified Data.Map                       as Map

insertLookup :: Ord k => k -> a -> Map k a -> (Maybe a, Map k a)
insertLookup = Map.insertLookupWithKey (\_ a _ -> a)



