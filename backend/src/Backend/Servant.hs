{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}
-- | Servant server for ServantApi, mounted at /sapi/* in Backend.hs
-- via 'serveSnap'. Coexists with the existing rhyolite + snap dispatch.
module Backend.Servant (servantServer) where

import Common.ServantApi (Pong (..), ServantApi)
import Control.Concurrent (threadDelay)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Snap.Core as Snap
import Servant.API ((:<|>) (..))
import Servant.Server (Server)
import qualified Servant.Types.SourceT as S

servantServer :: Server ServantApi '[] Snap.Snap
servantServer = pingHandler :<|> typewriterHandler

pingHandler :: Snap.Snap Pong
pingHandler = pure (Pong "pong from servant on snap" 1)

-- | Emit one word per Yield, ~200ms apart. servant frames each word
-- as a newline-terminated chunk; the client side decodes through
-- NewlineFraming + PlainText.
typewriterHandler :: Snap.Snap (S.SourceT IO Text)
typewriterHandler = pure $ S.SourceT ($ go 0)
  where
    words_ = T.words "the network is the computer ; messages arrive when messages arrive"
    n = length words_
    go i
      | i >= n    = S.Stop
      | otherwise = S.Effect $ do
          threadDelay 200000
          pure $ S.Yield (words_ !! i) (go (i + 1))
