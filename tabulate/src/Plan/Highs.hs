{-# LANGUAGE OverloadedStrings #-}
-- | Running the HiGHS solver on a MIP model.
--
-- The @MIP@ package has a HiGHS driver, but its reader rejects the solution file HiGHS writes today: the
-- file now carries @Objective_bound@ and @MIP_rel_gap@ lines the reader does not expect. This module
-- writes the model the same way (@MIP@'s LP renderer), runs the command, and reads the solution file by
-- its section headings, so further lines HiGHS may add are skipped rather than fatal.
module Plan.Highs
  ( runHighs
  , parseHighsSolution
  ) where

import Data.Scientific (Scientific)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy.IO as TLIO
import qualified Numeric.Optimization.MIP as MIP
import qualified Numeric.Optimization.MIP.LPFile as LPFile
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

-- | Solve a model with the given command, which is @highs@ or a wrapper that ends in it, and the
-- arguments that come before HiGHS's own. The time limit is HiGHS's @--time_limit@, in wall-clock seconds.
-- A run that leaves no readable solution file is an 'IOError'. HiGHS runs inside a private temporary
-- directory, so the model, the solution and the @Highs.log@ it writes where it runs are all removed.
runHighs :: FilePath -> [String] -> Maybe Double -> MIP.Problem Scientific -> IO (MIP.Solution Scientific)
runHighs command leading timeLimit problem = case LPFile.render MIP.def problem of
  Left err -> ioError (userError err)
  Right lp -> withSystemTempDirectory "plan-highs" $ \dir -> do
    let model = dir </> "model.lp"
        solution = dir </> "model.sol"
        limit = maybe [] (\sec -> ["--time_limit", show sec]) timeLimit
    TLIO.writeFile model lp
    let arguments = leading ++ ["--model_file", model, "--solution_file", solution] ++ limit
    _ <- readCreateProcessWithExitCode ((proc command arguments) {cwd = Just dir}) ""
    written <- doesFileExist solution
    if not written
      then ioError (userError "HiGHS wrote no solution file")
      else TIO.readFile solution >>= either (ioError . userError) pure . parseHighsSolution

-- | Read a HiGHS solution file: the model status, and the primal values when HiGHS holds a feasible
-- point. A point HiGHS itself marks infeasible is not read as a solution.
parseHighsSolution :: Text -> Either String (MIP.Solution Scientific)
parseHighsSolution text = do
  status <- case dropWhile T.null rows of
    ("Model status" : name : _) -> Right (statusOf name)
    _ -> Left "HiGHS solution file: no model status"
  primal <- case drop 1 (dropWhile (/= "# Primal solution values") rows) of
    [] -> Left "HiGHS solution file: no primal solution section"
    section -> Right (takeWhile (not . isOtherSection) section)
  case primal of
    ("Feasible" : body) -> do
      objective <- field "Objective" body
      (count, values) <- case break ("# Columns" `T.isPrefixOf`) body of
        (_, heading : rest) -> (,) <$> number "a column count" (T.drop 9 heading) <*> pure rest
        _ -> Left "HiGHS solution file: no columns"
      columns <- traverse column (take count values)
      if length columns /= count
        then Left "HiGHS solution file: fewer column values than it declares"
        else Right (MIP.Solution status (Just objective) (M.fromList columns))
    _ -> Right (MIP.Solution status Nothing M.empty)
  where
    rows = map T.strip (T.lines text)

    isOtherSection row = "# " `T.isPrefixOf` row && not ("# Columns" `T.isPrefixOf` row)

    field name body = case [value | row <- body, [key, value] <- [T.words row], key == name] of
      (value : _) -> number (T.unpack name) value
      [] -> Left ("HiGHS solution file: no " ++ T.unpack name)

    column row = case T.words row of
      [name, value] -> (,) (fromString (T.unpack name)) <$> number "a column value" value
      _ -> Left ("HiGHS solution file: unreadable column line " ++ show row)

    number :: Read a => String -> Text -> Either String a
    number what value =
      maybe (Left ("HiGHS solution file: " ++ what ++ " is not a number: " ++ show value)) Right
        (readMaybe (T.unpack (T.strip value)))

-- | HiGHS's model status as a @MIP@ status. A status that proves nothing, a limit reached included, is
-- unknown; whether a plan came with it is read from the primal section.
statusOf :: Text -> MIP.Status
statusOf name = case name of
  "Optimal" -> MIP.StatusOptimal
  "Infeasible" -> MIP.StatusInfeasible
  "Primal infeasible or unbounded" -> MIP.StatusInfeasibleOrUnbounded
  "Unbounded" -> MIP.StatusUnbounded
  _ -> MIP.StatusUnknown
