{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE TypeOperators #-}
module Common.ServantApi
  ( ServantApi
  , servantApi
  , Pong (..)
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Servant.API
import Servant.Types.SourceT (SourceT)

-- The pong payload returned by GET /sapi/ping. Trivial value type to
-- prove typed JSON round-trips through servant on top of snap.
data Pong = Pong
  { _pong_message :: !Text
  , _pong_count   :: !Int
  } deriving (Show, Eq, Generic, FromJSON, ToJSON)

-- The "sapi" prefix matches the obelisk-side route mount point in
-- 'Common.Route' — servant sees the full path because obelisk does
-- not strip the matched prefix from Snap's rqPathInfo before our
-- handler runs.
--
--   GET /sapi/ping        → one-shot JSON Pong
--   GET /sapi/typewriter  → newline-framed Text stream, one word per
--                           Yield (~200ms apart). Wired into the
--                           reflex-dom-jsaddle-streaming patterns on
--                           the frontend.
type ServantApi = "sapi" :>
  (    "ping"       :> Get '[JSON] Pong
  :<|> "typewriter" :> StreamGet NewlineFraming PlainText (SourceT IO Text)
  )

servantApi :: Proxy ServantApi
servantApi = Proxy
