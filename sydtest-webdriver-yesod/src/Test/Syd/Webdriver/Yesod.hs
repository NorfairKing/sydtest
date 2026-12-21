{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This is a helper module for 'Test.Syd.Webdriver' to let you use Yesod
-- routes to define webdriver tests.
module Test.Syd.Webdriver.Yesod
  ( -- * Defining webdriver tests with yesod
    webdriverYesodSpec,
    webdriverYesodSpecWithMiddlewares,

    -- * Implementing webdriver tests with yesod
    openRoute,
    openRouteWithParams,
    getCurrentRoute,
    currentRouteShouldBe,
    waitForRoute,

    -- ** Finding elements by I18N Messages
    getLinkTextI,
    findElemByLinkTextI,
    findElemByPartialLinkTextI,
    findElemByButtonTextI,
  )
where

import Control.Arrow
import Control.Concurrent (threadDelay)
import Control.Monad.Reader
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HTTP
import Network.URI
import Network.Wai (Middleware)
import Test.Syd
import Test.Syd.Wai
import Test.Syd.Webdriver
import Test.Syd.Yesod
import Test.WebDriver as WD
import qualified Yesod

-- | Run webdriver tests given a 'SetupFunc' for your app.
webdriverYesodSpec ::
  (Yesod.YesodDispatch app) =>
  (HTTP.Manager -> SetupFunc app) ->
  WebdriverSpec app ->
  Spec
webdriverYesodSpec appSetupFunc = webdriverSpec $ \man -> do
  site <- appSetupFunc man
  YesodClient {..} <- yesodClientSetupFunc man site
  pure (yesodClientSiteURI, yesodClientSite)

-- | Run webdriver tests given a 'SetupFunc' for your app.
webdriverYesodSpecWithMiddlewares ::
  (Yesod.YesodDispatch app) =>
  (HTTP.Manager -> SetupFunc app) ->
  [Middleware] ->
  WebdriverSpec app ->
  Spec
webdriverYesodSpecWithMiddlewares appSetupFunc middlewares = webdriverSpec $ \man -> do
  site <- appSetupFunc man
  YesodClient {..} <- yesodClientSetupFuncWithMiddlewares middlewares man site
  pure (yesodClientSiteURI, yesodClientSite)

-- | Open a given yesod 'Route'
openRoute ::
  (Yesod.RenderRoute app) =>
  Route app ->
  WebdriverTestM app ()
openRoute route = openRouteWithParams route []

-- | Open a given yesod 'Route' with parameters
openRouteWithParams ::
  (Yesod.RenderRoute app) =>
  Route app ->
  [(Text, Text)] ->
  WebdriverTestM app ()
openRouteWithParams route extraParams = do
  let (pathPieces, queryParams) = Yesod.renderRoute route
  let q = queryTextToQuery $ map (second Just) (queryParams <> extraParams)
  let pathBSBuilder = encodePath pathPieces q
  let pathBS = LB.toStrict (BB.toLazyByteString pathBSBuilder)
  case TE.decodeUtf8' pathBS of
    Left err ->
      liftIO $
        expectationFailure $
          unlines
            [ unwords
                [ "Failed to decode path from bytestring:",
                  show pathBS
                ],
              show err
            ]
    Right t -> openPath $ T.unpack t

-- | Get the current 'Route'
getCurrentRoute ::
  (Yesod.ParseRoute app) =>
  WebdriverTestM app (Route app)
getCurrentRoute = do
  currentUrl <- getCurrentURL
  case parseURI currentUrl of
    Nothing -> liftIO $ expectationFailure $ "Should have been able to parse the current url into an URI: " <> currentUrl
    Just URI {..} -> do
      let (textPieces, query_) = HTTP.decodePath $ TE.encodeUtf8 $ T.pack $ concat [uriPath, uriQuery]
          queryPieces = map unJust $ HTTP.queryToQueryText query_
      case Yesod.parseRoute (textPieces, queryPieces) of
        Nothing ->
          liftIO $
            expectationFailure $
              unlines
                [ "Should have been able to parse an App route from " <> currentUrl,
                  ppShow (textPieces, queryPieces)
                ]
        Just route -> pure route
  where
    unJust (a, Just b) = (a, b)
    unJust (a, Nothing) = (a, "")

-- | Wait for the current 'Route' to equal the given route, like
-- 'waitForRoute', and fail with the difference from the last route seen if
-- it does not.
currentRouteShouldBe ::
  (Show (Route app), Yesod.ParseRoute app) =>
  Route app ->
  WebdriverTestM app ()
currentRouteShouldBe expected = do
  result <- pollCurrentRoute $ \route -> if route == expected then Just () else Nothing
  case result of
    Right () -> pure ()
    Left actual -> liftIO $ actual `shouldBe` expected

-- | Wait until the current 'Route' is one that the given function accepts,
-- and return what the function produced from it.
--
-- A command such as clicking a submit button can return before the browser
-- has navigated to the resulting page, so the route right after it can
-- still be the old one.
-- This polls the current route instead, and fails with the last route seen
-- if no accepted route appears within a few seconds.
waitForRoute ::
  (Show (Route app), Yesod.ParseRoute app) =>
  (Route app -> Maybe a) ->
  WebdriverTestM app a
waitForRoute accept = do
  result <- pollCurrentRoute accept
  case result of
    Right a -> pure a
    Left actual ->
      liftIO $
        expectationFailure $
          unlines
            [ "Timed out waiting for an accepted route. The last route was:",
              ppShow actual
            ]

-- | Poll the current 'Route' until the given function accepts it, or give up
-- and return the last route seen.
pollCurrentRoute ::
  (Yesod.ParseRoute app) =>
  (Route app -> Maybe a) ->
  WebdriverTestM app (Either (Route app) a)
pollCurrentRoute accept = do
  start <- liftIO getMonotonicTime
  let go = do
        route <- getCurrentRoute
        case accept route of
          Just a -> pure (Right a)
          Nothing -> do
            now <- liftIO getMonotonicTime
            if now - start >= routeTimeoutSeconds
              then pure (Left route)
              else do
                liftIO $ threadDelay routePollIntervalMicroseconds
                go
  go

routeTimeoutSeconds :: Double
routeTimeoutSeconds = 10

routePollIntervalMicroseconds :: Int
routePollIntervalMicroseconds = 50_000

-- | Get the link text for a given I18N message.
--
-- This will only work if the language hasn't been set.
getLinkTextI :: (Yesod.RenderMessage app message) => message -> WebdriverTestM app Text
getLinkTextI message = do
  y <- asks webdriverTestEnvApp
  pure $ Yesod.renderMessage y [] message

-- | Find an 'Element', 'ByLinkText' the text obtained by 'getLinkTextI'
findElemByLinkTextI :: (Yesod.RenderMessage app message) => message -> WebdriverTestM app Element
findElemByLinkTextI message = getLinkTextI message >>= findElem . ByLinkText

-- | Find an 'Element', 'ByPartialLinkText' the text obtained by 'getLinkTextI'
findElemByPartialLinkTextI :: (Yesod.RenderMessage app message) => message -> WebdriverTestM app Element
findElemByPartialLinkTextI message = getLinkTextI message >>= findElem . ByPartialLinkText

-- | Find an 'Element', 'ByLinkText' the text obtained by 'getLinkTextI'
findElemByButtonTextI :: (Yesod.RenderMessage app message) => message -> WebdriverTestM app Element
findElemByButtonTextI message = do
  t <- getLinkTextI message
  findElem $ ByXPath $ mconcat ["//button[normalize-space()=\"", t, "\"]"]
