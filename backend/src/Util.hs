module Util where

import Data.List (intercalate)
import System.Random

safeHead :: [a] -> Maybe a
safeHead as = if not (null as) then Just (head as) else Nothing

makeRoomId :: RandomGen g => g -> (String, g)
makeRoomId g = foldl folder ("", g) [0 .. 3]
  where
    folder (roomId, g) _ =
      let (c, g') = randomR ('a', 'z') g
       in (roomId ++ [c], g')

-- Draws room ids until one is not taken. Each retry continues from the generator
-- left by the previous draw, so it cannot repeat the same draw forever.
makeUnusedRoomId :: (RandomGen g) => (String -> Bool) -> g -> (String, g)
makeUnusedRoomId isTaken g =
  let (roomId, g') = makeRoomId g
   in if isTaken roomId then makeUnusedRoomId isTaken g' else (roomId, g')
