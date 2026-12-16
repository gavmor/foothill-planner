-- | Sections a student already holds a place in -- registered, or on a waitlist -- as a planning request
-- states them, matched to one term's schedule snapshot by CRN.
--
-- A commitment is a fact about the student, not a choice a planner makes. Both planners keep it as given
-- and plan around it; neither checks it against the live schedule, and neither drops one it cannot find:
-- a CRN the term's snapshot does not list is a 'CommitmentError' that names it.
--
--  [@Registered@] the course is being taken in that term, in that section: its units count toward the
--    term's load, it can fill requirement slots and meet later prerequisites, and nothing else may overlap
--    it. It is kept even where the catalog's prerequisite is not shown as met; that is reported.
--  [@Waitlisted@] a seat is not assured, so the course counts toward nothing. Its meeting times are kept
--    free in case the seat opens, and the course is not planned a second time in that term.
module Commitment
  ( Standing (..)
  , Commitment (..)
  , Committed (..)
  , CommitmentError (..)
  , resolveCommitments
  , renderCommitmentError
  ) where

import Data.List (intercalate, nub, (\\))

import Schedule

data Standing = Registered | Waitlisted deriving (Eq, Ord, Show)

-- | One stated commitment: the section's CRN and the student's standing in it.
data Commitment = Commitment
  { cmCrn :: String
  , cmStanding :: Standing
  } deriving (Eq, Ord, Show)

-- | A stated commitment found in a term's schedule.
data Committed = Committed
  { cdOffer :: Offering
  , cdSection :: Section
  , cdStanding :: Standing
  } deriving (Eq, Show)

data CommitmentError
  = UnknownCrn String                -- ^ no section of the term's snapshot carries this CRN
  | StatedTwice String               -- ^ the same CRN stated more than once
  | RegisteredTwice String [String]  -- ^ a course, and the CRNs of two or more of its sections stated as registered
  deriving (Eq, Show)

-- | Find each stated CRN among one term's offerings. Every problem is reported, not only the first.
resolveCommitments :: [Offering] -> [Commitment] -> Either [CommitmentError] [Committed]
resolveCommitments offerings stated
  | null errors = Right found
  | otherwise = Left errors
  where
    crns = map cmCrn stated
    sectionsWith crn = [(o, s) | o <- offerings, s <- ofSections o, secCrn s == crn]
    found = [Committed o s (cmStanding c) | c <- stated, (o, s) : _ <- [sectionsWith (cmCrn c)]]
    registered = [(ofId (cdOffer c), secCrn (cdSection c)) | c <- found, cdStanding c == Registered]
    errors =
      [StatedTwice c | c <- nub (crns \\ nub crns)]
        ++ [UnknownCrn c | c <- nub crns, null (sectionsWith c)]
        ++ [ RegisteredTwice course theirs
           | course <- nub (map fst registered)
           , let theirs = [crn | (course', crn) <- registered, course' == course]
           , length theirs > 1 ]

-- | One sentence for a reader, naming the term the commitments were stated for.
renderCommitmentError :: String -> CommitmentError -> String
renderCommitmentError term err = case err of
  UnknownCrn crn -> "CRN " ++ crn ++ " is not in the " ++ term ++ " schedule snapshot"
  StatedTwice crn -> "CRN " ++ crn ++ " is stated more than once for " ++ term
  RegisteredTwice course crns ->
    course ++ " is stated as registered in " ++ show (length crns) ++ " sections in " ++ term
      ++ " (CRN " ++ intercalate ", CRN " crns ++ "); a course is taken once"
