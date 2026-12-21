{-# LANGUAGE OverloadedStrings #-}

module Test.Syd.Webdriver.YesodSpec (spec) where

import Path
import Path.IO
import Test.Syd
import Test.Syd.Path
import Test.Syd.Webdriver
import Test.Syd.Webdriver.Yesod
import Test.Syd.Webdriver.Yesod.App
import Test.WebDriver (Selector (ByTag), click, findElem)

spec :: Spec
spec = exampleAppSpec $ do
  it "can navigate to home" $
    openRoute HomeR

  describe "currentRouteShouldBe" $
    it "waits for the navigation that a form submission causes" $ do
      openRoute SlowFormR
      findElem (ByTag "button") >>= click
      currentRouteShouldBe DoneR

  describe "waitForRoute" $
    it "waits for the navigation that a form submission causes" $ do
      openRoute SlowFormR
      findElem (ByTag "button") >>= click
      route <- waitForRoute $ \r -> if r == DoneR then Just r else Nothing
      liftIO $ route `shouldBe` DoneR

exampleAppSpec :: WebdriverSpec App -> Spec
exampleAppSpec = webdriverYesodSpec $ \_ -> do
  tdir <- tempDirSetupFunc "sydtest-yesod"
  sessionKeyFile <- resolveFile tdir "client_session_key.aes"
  pure $ App {appSessionKeyFile = fromAbsFile sessionKeyFile}
