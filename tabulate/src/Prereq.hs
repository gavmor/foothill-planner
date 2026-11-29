-- | Read a Foothill "Prerequisite:" string and say whether a student's completed courses satisfy it.
--
-- The catalog gives prose, not data. We extract course codes ("MATH 48B") and split clauses on
-- "and"; alternatives within a clause are "or". Anything prose-only (placement, audition,
-- "or equivalent") is reported as 'PrCheck' rather than guessed.
module Prereq
  ( PrereqStatus (..)
  , prereqStatus
  , codesIn
  , missingCodes
  , clauses
  ) where

import Data.Char (isAlpha, isDigit, isUpper, toLower)
import Data.List (isInfixOf, nub)
import qualified Data.Set as S

data PrereqStatus
  = PrOK
  | PrCheck String      -- cannot be decided from codes; text says why
  | PrUnmet [String]    -- codes needed, none held
  deriving (Show, Eq)

hedges :: [String]
hedges = ["equivalent", "placement", "audition", "consent", "permission", "proficiency", "eligib", "instructor", "multiple measures", "assessment"]

clauses :: String -> [String]
clauses s = go (words s) [] []
  where
    go [] cur acc = reverse (finish cur acc)
    go (w : ws) cur acc
      | map toLower w == "and" = go ws [] (finish cur acc)
      | otherwise = go ws (cur ++ [w]) acc
    finish cur acc = if null cur then acc else unwords cur : acc

-- | Course codes mentioned in a string: an upper-case subject followed by a number-like token.
codesIn :: String -> [String]
codesIn s = nub (scan Nothing (map strip (words (map sep s))))
  where
    sep c = if c `elem` ",;()/" then ' ' else c
    strip = reverse . dropWhile (== '.') . reverse
    -- "ANTH 1 or 1H": a bare number right after "or" inherits the previous subject.
    scan _ (a : b : rest)
      | isSubject a, isNumber' b = (a ++ " " ++ b) : scan (Just a) rest
    scan (Just subj) ("or" : b : rest)
      | isNumber' b, all (\c -> isDigit c || isAlpha c) b, any isDigit (take 1 b) = (subj ++ " " ++ b) : scan (Just subj) rest
    scan subj (_ : rest) = scan subj rest
    scan _ [] = []
    isSubject w = length w >= 2 && length w <= 5 && all (\c -> isUpper c || c == '_') w
    isNumber' w = startsLikeNumber w && all (\c -> isDigit c || isAlpha c) w
    startsLikeNumber (c : cs) = isDigit c || (c == 'C' && any isDigit (take 1 cs))
    startsLikeNumber [] = False

-- | Status given codes held (completed, or planned in an earlier term).
prereqStatus :: S.Set String -> String -> PrereqStatus
prereqStatus held txt
  | null (words txt) = PrOK
  | otherwise = foldr combine PrOK (map clauseStatus (clauses txt))
  where
    clauseStatus c =
      let cs = codesIn c
          low = map toLower c
          otherHedge = any (`isInfixOf` low) (filter (/= "equivalent") hedges)
      in if any (`S.member` held) cs then PrOK
         else if otherHedge || null cs then PrCheck (strip' c)   -- placement, audition, prose-only: a human must decide
         else PrUnmet cs   -- named courses, even "or equivalent": equivalence is never assumed (use an explicit assumption)
    strip' = unwords . words
    combine a b = case (a, b) of
      (PrUnmet x, PrUnmet y) -> PrUnmet (nub (x ++ y))
      (PrUnmet x, _) -> PrUnmet x
      (_, PrUnmet y) -> PrUnmet y
      (PrCheck x, PrCheck y) -> PrCheck (x ++ "; " ++ y)
      (PrCheck x, _) -> PrCheck x
      (_, PrCheck y) -> PrCheck y
      _ -> PrOK

-- | Codes a student would still need (for planning an earlier-term prerequisite course).
missingCodes :: S.Set String -> String -> [String]
missingCodes held txt = case prereqStatus held txt of
  PrUnmet cs -> cs
  _ -> []
