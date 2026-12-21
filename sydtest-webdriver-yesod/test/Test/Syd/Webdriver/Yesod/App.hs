{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Test.Syd.Webdriver.Yesod.App where

import Control.Concurrent (threadDelay)
import Yesod

data App = App {appSessionKeyFile :: !FilePath}

mkYesod
  "App"
  [parseRoutes|

    / HomeR GET
    /slow-form SlowFormR GET POST
    /done DoneR GET
|]

instance Yesod App where
  makeSessionBackend App {..} = Just <$> defaultClientSessionBackend 30 appSessionKeyFile

instance RenderMessage App FormMessage where
  renderMessage _ _ = defaultFormMessage

getHomeR :: Handler Html
getHomeR = pure "Hello, world! (GET)"

getSlowFormR :: Handler Html
getSlowFormR =
  withUrlRenderer
    [hamlet|
      <form method=post action=@{SlowFormR}>
        <button type=submit>Submit
    |]

-- | Respond slowly, so that a test only sees the resulting route if it waits
-- for the navigation.
postSlowFormR :: Handler Html
postSlowFormR = do
  liftIO $ threadDelay 500_000
  redirect DoneR

getDoneR :: Handler Html
getDoneR = pure "Done"
