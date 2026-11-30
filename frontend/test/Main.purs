module Test.Main (main) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Tender.Browser (sessionFromPath)
import Tender.Types (SessionId(..))
import Test.Contract as Contract
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Update as Update
import Test.View as View

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  Contract.spec
  Update.spec
  View.spec

  describe "sessionFromPath" do
    it "is empty at the root" do
      sessionFromPath "/" `shouldEqual` Nothing
    it "reads the session" do
      sessionFromPath "/abc" `shouldEqual` Just (SessionId "abc")
    it "ignores a trailing slash" do
      sessionFromPath "/abc/" `shouldEqual` Just (SessionId "abc")
