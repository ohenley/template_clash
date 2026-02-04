-- @createDomain@ below generates a warning about orphan instances, but we like
-- our code to be warning-free.
{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Template where

import Clash.Prelude
import Noize

-- Create a domain with the frequency of your input clock. For this example we used
-- 50 MHz.
createDomain vSystem{vName="Dom50", vPeriod=hzToPeriod 50e6}

topEntity
  :: Clock System
  -> Reset System
  -> Enable System
  -> Signal System Bool
topEntity clk rst en = withClockResetEnable clk rst en $ pure True
