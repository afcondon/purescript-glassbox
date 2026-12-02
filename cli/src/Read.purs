-- | Glassbox.CLI.Read
-- |
-- | Reading machines from a directory, through the real codec. Shared by the
-- | machine subcommands and the ensemble ones.
module Glassbox.CLI.Read
  ( Machine
  , readMachines
  ) where

import Prelude

import Data.Array (filter, mapMaybe, sort)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), stripSuffix)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (error)
import Glassbox.Codec.JSON (parseSpec)
import Glassbox.Spec (Spec)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile, readdir)
import Node.Path (FilePath, concat)
import Node.Process (setExitCode)

type Machine = { name :: String, spec :: Spec }

-- | Every `*.json` in a directory, decoded through the real codec.
-- |
-- | Decoding rather than reading the JSON directly is the point: a tool that
-- | parsed the file its own way could describe a machine the runtime would
-- | reject. This one can only emit what Glassbox itself accepts.
-- |
-- | An ensemble (`*.ensemble.json`) and a population (`*.population.json`)
-- | may sit beside the machines they join; they are not machines, and are
-- | passed over here.
readMachines :: FilePath -> Effect (Array Machine)
readMachines dir = do
  entries <- readdir dir
  let names = sort (filter (_ /= "") (map basename entries))
  results <- traverse decode names
  pure (mapMaybe identity results)
  where
  basename entry = case stripSuffix (Pattern ".json") entry of
    Just n
      | isCompanion n -> ""
      | otherwise -> n
    Nothing -> ""

  isCompanion n = case stripSuffix (Pattern ".ensemble") n, stripSuffix (Pattern ".population") n of
    Nothing, Nothing -> false
    _, _ -> true

  decode name = do
    source <- readTextFile UTF8 (concat [ dir, name <> ".json" ])
    case parseSpec source of
      Left err -> do
        error $ "!! " <> name <> ".json: " <> err
        setExitCode 1
        pure Nothing
      Right spec -> pure (Just { name, spec })
