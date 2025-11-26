{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE NoImplicitPrelude   #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeFamilies        #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE DeriveGeneric       #-}

module Main where

import           Prelude                          (IO, print, putStrLn, String)
import qualified Prelude                          as H

import           PlutusTx
import           PlutusTx.Prelude                 hiding (Semigroup(..), unless, ($))
import           Plutus.V2.Ledger.Api
  ( BuiltinData
  , ScriptContext (..)
  , TxInfo (..)
  , Validator
  , mkValidatorScript
  , PubKeyHash
  )
import           Plutus.V2.Ledger.Contexts
  ( txSignedBy
  , scriptContextTxInfo
  )

import qualified Data.ByteString.Lazy             as LBS
import qualified Data.ByteString.Short            as SBS
import           Codec.Serialise                  (serialise)

import           Cardano.Api                      (writeFileTextEnvelope)
import           Cardano.Api.Shelley              (PlutusScript (..), PlutusScriptV2)

--------------------------------------------------------------------------------
-- Datum & Redeemer types
--------------------------------------------------------------------------------

-- | Perpetual vAMM pool state.
-- All integers are just raw integers; you can decide scaling (e.g. 1e6) later.
data PerpPool = PerpPool
    { ppOwner       :: PubKeyHash  -- admin/keeper that can update funding/index
    , ppVResA       :: Integer     -- virtual reserve of base asset
    , ppVResB       :: Integer     -- virtual reserve of quote asset
    , ppIndexPrice  :: Integer     -- external index price (scaled)
    , ppFundingRate :: Integer     -- funding rate (per interval, scaled)
    , ppFeeBps      :: Integer     -- trading fee in basis points
    }
PlutusTx.unstableMakeIsData ''PerpPool
-- (no makeLift – same as your catering example)

-- | Actions users/keepers can perform on the pool.
-- This is deliberately simple; you can expand payloads later.
data PerpAction
    -- Open a new position (or increase), with given size and margin.
    -- 'size' can be positive (long) or negative (short).
    = Open
        { paSize   :: Integer      -- position size (signed)
        , paMargin :: Integer      -- margin in collateral units
        , paTrader :: PubKeyHash   -- trader's PubKeyHash
        }
    -- Close a position (or part of it) for a trader.
    | Close
        { paCloseTrader :: PubKeyHash
        }
    -- Adjust margin on an existing position (add/remove margin).
    | AdjustMargin
        { paDeltaMargin :: Integer
        , paAdjTrader   :: PubKeyHash
        }
    -- Keeper/admin updates index price + funding rate.
    | SettleFunding
        { paNewIndexPrice  :: Integer
        , paNewFundingRate :: Integer
        }
PlutusTx.unstableMakeIsData ''PerpAction
-- (no makeLift – same as your catering example)

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

{-# INLINABLE vammPrice #-}
-- | Derive vAMM price from virtual reserves.
-- For now we keep it super simple: price = vResB / vResA (scaled however you like).
vammPrice :: PerpPool -> Integer
vammPrice pool =
    let resA = ppVResA pool
        resB = ppVResB pool
    in if resA == 0
          then traceError "vAMM: vResA is zero"
          else resB `divide` resA

{-# INLINABLE isPositive #-}
isPositive :: Integer -> Bool
isPositive x = x > 0

{-# INLINABLE nonZero #-}
nonZero :: Integer -> Bool
nonZero x = x /= 0

--------------------------------------------------------------------------------
-- Core validator (skeleton for vAMM perp logic)
--------------------------------------------------------------------------------

{-# INLINABLE mkVammPerpValidator #-}
mkVammPerpValidator :: PerpPool -> PerpAction -> ScriptContext -> Bool
mkVammPerpValidator pool action ctx =
    case action of

      --------------------------------------------------------------------------
      -- Open position
      --------------------------------------------------------------------------
      Open size margin trader ->
           traceIfFalse "open: trader must sign" traderSigned
        && traceIfFalse "open: size must be non-zero" (nonZero size)
        && traceIfFalse "open: margin must be positive" (isPositive margin)
        && traceIfFalse "open: fee bps must be >= 0" (ppFeeBps pool >= 0)
        -- TODO: add your invariants:
        --   * compute new virtual reserves from trade
        --   * ensure health >= 0
        --   * ensure constant-product (or your chosen invariant) is respected

      --------------------------------------------------------------------------
      -- Close position
      --------------------------------------------------------------------------
      Close trader ->
           traceIfFalse "close: trader must sign" (txSignedBy info trader)
        -- TODO: check that trader's position is actually reduced/closed
        --       and that PnL + fees + margin are settled correctly.

      --------------------------------------------------------------------------
      -- Adjust margin
      --------------------------------------------------------------------------
      AdjustMargin delta trader ->
           traceIfFalse "adjust: trader must sign" (txSignedBy info trader)
        && traceIfFalse "adjust: delta margin cannot be zero" (nonZero delta)
        -- TODO: check that after margin removal, position is still healthy.
        --       If adding margin, just ensure no overflow / weirdness.

      --------------------------------------------------------------------------
      -- Settle funding / update oracle
      --------------------------------------------------------------------------
      SettleFunding newIdx newFunding ->
           traceIfFalse "funding: owner must sign" ownerSigned
        && traceIfFalse "funding: index price must be non-negative" (newIdx >= 0)
        && traceIfFalse "funding: funding rate must be in allowed range"
              (newFunding >= (-1000000) && newFunding <= 1000000)
        -- TODO: actually verify that:
        --   * pool datum in outputs has ppIndexPrice = newIdx
        --   * pool datum in outputs has ppFundingRate = newFunding
        --   * funding PnL is applied to all open positions if you model them here.
  where
    info :: TxInfo
    info = scriptContextTxInfo ctx

    traderSigned :: Bool
    traderSigned =
      case action of
        Open _ _ t        -> txSignedBy info t
        Close t           -> txSignedBy info t
        AdjustMargin _ t  -> txSignedBy info t
        SettleFunding _ _ -> False  -- not relevant here

    ownerSigned :: Bool
    ownerSigned = txSignedBy info (ppOwner pool)

--------------------------------------------------------------------------------
-- Wrap & compile
--------------------------------------------------------------------------------

{-# INLINABLE wrapped #-}
wrapped :: BuiltinData -> BuiltinData -> BuiltinData -> ()
wrapped d r c =
    let pool = unsafeFromBuiltinData d :: PerpPool
        act  = unsafeFromBuiltinData r :: PerpAction
        ctx  = unsafeFromBuiltinData c :: ScriptContext
    in if mkVammPerpValidator pool act ctx
         then ()
         else traceError "vAMM Perp: validation failed"

validator :: Validator
validator = mkValidatorScript $$(PlutusTx.compile [|| wrapped ||])

--------------------------------------------------------------------------------
-- Write validator to file
--------------------------------------------------------------------------------

saveValidator :: IO ()
saveValidator = do
    let scriptSerialised = serialise validator
        scriptShortBs    = SBS.toShort (LBS.toStrict scriptSerialised)
        plutusScript     = PlutusScriptSerialised scriptShortBs :: PlutusScript PlutusScriptV2
    r <- writeFileTextEnvelope "vamm-perp-validator.plutus" Nothing plutusScript
    case r of
      Left err -> print err
      Right () -> putStrLn " vAMM perp validator written to: vamm-perp-validator.plutus"

main :: IO ()
main = saveValidator
