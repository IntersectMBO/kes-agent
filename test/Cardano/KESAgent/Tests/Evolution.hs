{-# LANGUAGE OverloadedStrings #-}

module Cardano.KESAgent.Tests.Evolution
where

import Cardano.KESAgent.KES.Evolution
import Cardano.KESAgent.KES.OCert

import qualified Data.Aeson as JSON
import Data.Time (UTCTime, addUTCTime)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Evolution"
    [ testCase "fractional slot length" test_fractionalSlotLength
    , testCase "time to next period rounds up" test_roundUp
    , testCase "before system start" test_beforeSystemStart
    , testCase "integer slot length" test_integerSlotLength
    ]

genesisJSON :: JSON.Value
genesisJSON =
  JSON.object
    [ "slotLength" JSON..= (0.1 :: Double)
    , "slotsPerKESPeriod" JSON..= (129600 :: Int)
    , "systemStart" JSON..= ("2026-01-01T00:00:00Z" :: String)
    ]

fractionalConfig :: IO EvolutionConfig
fractionalConfig = either assertFailure pure $ JSON.eitherDecode (JSON.encode genesisJSON)

-- A KES period lasts 129600 * 0.1 s = 12960 s.
test_fractionalSlotLength :: Assertion
test_fractionalSlotLength = do
  config <- fractionalConfig
  let now = addUTCTime 38885 (systemStart config)
  assertEqual "period" 3 (unKESPeriod $ getCurrentKESPeriodAt now config)
  assertEqual "microseconds to next period" 12955000000 (getTimeToNextKESPeriodAt now config)

-- Period 3 ends at 4 * 12960 = 51840 s. At 38885.0000004 s, 12954.9999996 s
-- remain, which is 12954999999.6 us and rounds up to 12955000000 us.
test_roundUp :: Assertion
test_roundUp = do
  config <- fractionalConfig
  let now = addUTCTime 38885.0000004 (systemStart config)
  assertEqual "period" 3 (unKESPeriod $ getCurrentKESPeriodAt now config)
  assertEqual "microseconds to next period" 12955000000 (getTimeToNextKESPeriodAt now config)

-- 100 s before the start, period 0 ends 12960 + 100 = 13060 s from now.
test_beforeSystemStart :: Assertion
test_beforeSystemStart = do
  config <- fractionalConfig
  let now = addUTCTime (-100) (systemStart config)
  assertEqual "period" 0 (unKESPeriod $ getCurrentKESPeriodAt now config)
  assertEqual "microseconds to next period" 13060000000 (getTimeToNextKESPeriodAt now config)

test_integerSlotLength :: Assertion
test_integerSlotLength = do
  config <-
    either assertFailure pure $
      JSON.eitherDecode
        "{\"slotLength\": 1, \"slotsPerKESPeriod\": 129600, \"systemStart\": \"2026-01-01T00:00:00Z\"}"
  let now = addUTCTime 129600 (systemStart config) :: UTCTime
  assertEqual "period" 1 (unKESPeriod $ getCurrentKESPeriodAt now config)
