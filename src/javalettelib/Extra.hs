module Extra where

import           Control.Monad.Except
import           Data.Map             (Map)
import qualified Data.Map             as Map
import Control.Monad.State

-- | Inserts a new element. Also returns the replaced element, if any.
insertLookup :: Ord k => k -> a -> Map k a -> (Maybe a, Map k a)
insertLookup = Map.insertLookupWithKey (\_ a _ -> a)

-- | Analogous to 'either'.
except :: (e -> b) -> (a -> b) -> Except e a -> b
except f g = either f g . runExcept

-- | Recover form an exception.
fromExcept :: (e -> a) -> Except e a -> a
fromExcept f = either f id . runExcept

-- | Discards state changes.
localState :: MonadState s m => m a -> m a
localState ma = do
  s <- get
  r <- ma
  put s
  return r
