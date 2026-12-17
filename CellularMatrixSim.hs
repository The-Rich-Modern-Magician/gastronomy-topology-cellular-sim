{-# LANGUAGE RecordWildCards #-}

module CellularMatrixSim where

import Text.Printf (printf)

data IngestionModel
  = RefinedConfectionery
  | FilteredJuice
  | IntactFruitMatrix
  deriving (Show, Eq)

data BioPacket = BioPacket
  { modelName            :: String
  , sugarPayloadGrams    :: Double
  , fiberMatrixIntegrity :: Double
  , structuredWaterRatio :: Double
  , volatileAromaDensity :: Double
  } deriving (Show)

data MetabolicSnapshot = MetabolicSnapshot
  { timeMinutes          :: Double
  , bloodGlucoseDelta    :: Double
  , vagalSatietySignal   :: Double
  , osmoticThirstStress  :: Double
  , retronasalReward     :: Double
  } deriving (Show)

presetPacket :: IngestionModel -> BioPacket
presetPacket RefinedConfectionery = BioPacket
  { modelName            = "Refined Confectionery"
  , sugarPayloadGrams    = 30.0
  , fiberMatrixIntegrity = 0.0
  , structuredWaterRatio = 0.05
  , volatileAromaDensity = 0.15
  }
presetPacket FilteredJuice = BioPacket
  { modelName            = "Filtered Juice"
  , sugarPayloadGrams    = 30.0
  , fiberMatrixIntegrity = 0.05
  , structuredWaterRatio = 0.40
  , volatileAromaDensity = 0.25
  }
presetPacket IntactFruitMatrix = BioPacket
  { modelName            = "Intact Fruit Matrix"
  , sugarPayloadGrams    = 30.0
  , fiberMatrixIntegrity = 0.95
  , structuredWaterRatio = 0.92
  , volatileAromaDensity = 0.95
  }

simulateAtTime :: BioPacket -> Double -> MetabolicSnapshot
simulateAtTime BioPacket{..} t =
  let
    absorptionRateK   = 0.085 * (1.0 - 0.72 * fiberMatrixIntegrity)
    glucoseDelta      = sugarPayloadGrams * absorptionRateK * t * exp (1.0 - absorptionRateK * t) * 0.45
    mechanicalStretch = fiberMatrixIntegrity * exp (-0.012 * t)
    incretinResponse  = (1.0 - exp (-0.04 * t)) * (0.3 + 0.7 * fiberMatrixIntegrity)
    satiety           = min 1.0 (0.55 * mechanicalStretch + 0.55 * incretinResponse)
    osmoticStress     = max 0.0 ((sugarPayloadGrams / 30.0) * (1.0 - structuredWaterRatio) * exp (-0.02 * t))
    masticationWindow = exp (-0.08 * t)
    aromaReward       = volatileAromaDensity * (0.4 + 0.6 * fiberMatrixIntegrity) * masticationWindow
  in MetabolicSnapshot
      { timeMinutes         = t
      , bloodGlucoseDelta   = glucoseDelta
      , vagalSatietySignal  = satiety
      , osmoticThirstStress = osmoticStress
      , retronasalReward    = aromaReward
      }

runComparison :: IngestionModel -> IO ()
runComparison model = do
  let pkt   = presetPacket model
      times = [5, 15, 30, 60, 90, 120]
  putStrLn $ "\n=== Model: " ++ modelName pkt ++ " ==="
  putStrLn "Time(m) | GlucoseSpike | Satiety(>=0.70) | OsmoticThirst | AromaReward"
  putStrLn "----------------------------------------------------------------------"
  mapM_ (\t -> do
    let MetabolicSnapshot{..} = simulateAtTime pkt t
        satietyStatus = if vagalSatietySignal >= 0.70 then " [SATIATED]" else ""
    printf "%7.0f | %12.2f | %8.2f%-6s | %13.2f | %11.2f\n"
      timeMinutes bloodGlucoseDelta vagalSatietySignal satietyStatus osmoticThirstStress retronasalReward
    ) times

main :: IO ()
main = do
  putStrLn "Gastronomy Topology #02: Bio-Encapsulation & Satiety Simulation"
  runComparison RefinedConfectionery
  runComparison FilteredJuice
  runComparison IntactFruitMatrix
