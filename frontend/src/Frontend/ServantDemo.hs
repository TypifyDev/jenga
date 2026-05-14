{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- | Demo widget driving the typed servant API from 'Common.ServantApi'
-- through the servant-jsaddle client. Two parts:
--
--   * 'Ping' button — calls the one-shot @GET \/sapi\/ping@ endpoint.
--   * 'Start typewriter' button — drives the streaming
--     @GET \/sapi\/typewriter@ endpoint through 'performStreamEvent'
--     and accumulates words as they arrive.
--
-- Mounted inside the existing FrontendRoute_Main page in 'Frontend.hs'.
module Frontend.ServantDemo (servantStreamDemo) where

import Common.ServantApi (Pong (..), ServantApi)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import Language.Javascript.JSaddle (liftJSM)
import Reflex.Dom.Core
import Reflex.Dom.JSaddleStreaming (StreamMsg (..), performStreamEvent)
import Servant.API ((:<|>) (..))
import Servant.Client.JSaddle (BaseUrl (..), ClientM, Scheme (..), client, mkClientEnv, runClientM)
import qualified Servant.Types.SourceT as ST

pingC            :: ClientM Pong
streamTypewriter :: ClientM (ST.SourceT IO Text)
pingC :<|> streamTypewriter = client (Proxy @ServantApi)

-- | Render inside a 'prerender_' — the typed client + the streaming
-- bridge both need 'MonadJSM (Performable m)', which only the client
-- side of obelisk's prerender split satisfies.
servantStreamDemo
  :: ( DomBuilder t m
     , Prerender t m
     )
  => m ()
servantStreamDemo = do
  el "h2" $ text "Servant demo"
  el "p"  $ text "Two endpoints from Common.ServantApi exercised through the typed jsaddle client."
  prerender_ blank $ do
    -- Hardcoded base URL for now — pull from MyFrontendConfig later if
    -- you want this to work outside `ob run`'s default port.
    let env = mkClientEnv (BaseUrl Http "localhost" 8020 "")

    el "h3" $ text "GET /sapi/ping (one-shot JSON)"
    pingBtnE  <- button "Ping"
    pingRespE <- performEvent $ ffor pingBtnE $ \_ -> liftJSM (runClientM pingC env)
    pingD     <- holdDyn Nothing (Just <$> pingRespE)
    el "div" $ dyn_ $ ffor pingD $ \case
      Nothing                  -> blank
      Just (Left e)            -> text $ "error: " <> T.pack (show e)
      Just (Right (Pong m n))  -> text $ m <> " (count=" <> T.pack (show n) <> ")"

    el "h3" $ text "GET /sapi/typewriter (streaming text)"
    el "p"  $ text "Emits one word per ~200ms over NewlineFraming. Click start; words accumulate as they arrive."
    startE <- button "Start typewriter"
    msgE   <- performStreamEvent env streamTypewriter startE
    let wordE = fmapMaybe (\case StreamVal w -> Just w; _ -> Nothing) msgE
    wordsD <- foldDyn (\w acc -> acc ++ [w]) [] wordE
    el "div" $ dyn_ $ ffor wordsD $ \ws ->
      el "pre" $ text (T.unwords ws)
