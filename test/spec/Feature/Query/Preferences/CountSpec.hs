module Feature.Query.Preferences.CountSpec where

import Network.HTTP.Types
import Protolude hiding (get)
import Test.Hspec
import Test.Hspec.Wai

import SpecHelper

spec :: SpecWithConfig
spec withConfig = withConfig baseCfg $
  describe "test Prefer: count" $ do
    context "when count is allowed" $ do
      it "does not add warning header" $ do
        request methodGet "/items?limit=0" [("Prefer", "handling=lenient"), ("Prefer", "count=exact")] ""
          `shouldRespondWith` ResponseMatcher
            { matchStatus = 206,
              matchHeaders = [matchHeaderAbsent "Warning"],
              matchBody = MatchBody (\_ _ -> Nothing) -- match any body
            }
    context "when count is disallowed" $ do
      it "adds warning header" $ do
        request methodGet "/items?limit=0" [("Prefer", "handling=lenient"), ("Prefer", "count=planned")] ""
          `shouldRespondWith` ResponseMatcher
            { matchStatus = 200,
              matchHeaders = [matchHeaderValuePresent "Warning" "count=planned"],
              matchBody = MatchBody (\_ _ -> Nothing) -- match any body
            }

        request methodGet "/items?limit=0" [("Prefer", "handling=lenient"), ("Prefer", "count=estimated")] ""
          `shouldRespondWith` ResponseMatcher
            { matchStatus = 200,
              matchHeaders = [matchHeaderValuePresent "Warning" "count=estimated"],
              matchBody = MatchBody (\_ _ -> Nothing) -- match any body
            }
