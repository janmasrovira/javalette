module Extra where

import           Control.Monad.Except
import           Data.Map             (Map)
import qualified Data.Map             as Map

insertLookup :: Ord k => k -> a -> Map k a -> (Maybe a, Map k a)
insertLookup = Map.insertLookupWithKey (\_ a _ -> a)

except :: (e -> b) -> (a -> b) -> Except e a -> b
except f g = either f g . runExcept

fromExcept :: (e -> a) -> Except e a -> a
fromExcept f = either f id . runExcept


