-- | One printable page per programme: a ladder down the page from what you hold today to the degree, in two
-- lanes that are built the same way. The left lane is things as they stand. The right lane is what changes
-- if Foothill accepts the UCSC courses its equivalency list matches: boxes for the classes it adds (+) and
-- drops (−), and the same bar and number for the requirements still open. Nothing is drawn twice: a class
-- both readings share is in the left lane only, and the right lane is empty where nothing differs.
--
-- Each row is a quarter. A line joins a class to the later class it unlocks, and under the quarter is a
-- bar of the requirements met so far, with the number still open.
--
-- Letter portrait in points, so sizes are print sizes (nothing under 8 pt); white paper, no background.
module RoadPage (RoadPage (..), renderRoadPage) where

import Data.List (intercalate, intersect)
import Text.XML.Light

import River
import SvgKit

data RoadPage = RoadPage
  { rpAsIs :: River   -- ^ things as they stand: the left lane
  , rpIf :: River     -- ^ if Foothill accepts the UCSC courses: the right lane
  , rpCap :: Double   -- ^ units a quarter, for the footnote
  }

pageW, pageH, margin, labelW, mainW, gap :: Double
pageW = 612
pageH = 792
margin = 36
labelW = 64
mainW = 250
gap = 14

ink, muted, faint, rule, paleFill, violet, violetTint :: String
ink = "#1C242B"
muted = "#52606D"
faint = "#8A94A0"
rule = "#E3E0D9"
paleFill = "#F6F4EF"
violet = "#6B4FA0"
violetTint = "#F1EDF8"

-- | Strong colour and tint for a programme, by its place in the resolved programme list. A colour
-- is never chosen by testing a display name for a major.
roadColours :: [(String, String)]
roadColours =
  [ ("#C2592B", "#FDF2EC"), ("#2B5EA7", "#EEF4FC"), ("#1F7A5E", "#EBF6F2")
  , ("#7E4296", "#F5EEF9"), ("#9E2E4A", "#FBEDF1") ]

colours :: River -> (String, String)
colours r = roadColours !! (rvPalette r `mod` length roadColours)

renderRoadPage :: RoadPage -> String
renderRoadPage p = ppTopElement root
  where
    root = el "svg"
      [ ("xmlns", "http://www.w3.org/2000/svg")
      , ("viewBox", unwords ["0", "0", num pageW, num pageH])
      , ("width", num pageW ++ "pt"), ("height", num pageH ++ "pt")
      , ("font-family", "DejaVu Sans, Helvetica, Arial, sans-serif") ]
      (header p ++ ladder p ++ footer p)

text :: Double -> Double -> Double -> Bool -> String -> String -> String -> Element
text x y size bold fill anchor s =
  txt ([("x", num x), ("y", num y), ("font-size", num size), ("fill", fill), ("text-anchor", anchor)]
        ++ [("font-weight", "bold") | bold]) s

rect :: Double -> Double -> Double -> Double -> Double -> String -> String -> Bool -> Double -> Element
rect x y w h rx fill stroke dashed sw = el "rect"
  ([ ("x", num x), ("y", num y), ("width", num w), ("height", num h), ("rx", num rx), ("fill", fill), ("stroke", stroke), ("stroke-width", num sw) ]
   ++ [("stroke-dasharray", "4 3") | dashed]) []

bar :: Double -> Double -> Double -> Double -> String -> Element
bar x y w h fill = el "rect" [("x", num x), ("y", num y), ("width", num w), ("height", num h), ("fill", fill)] []

whole :: Double -> String
whole x = show (round x :: Int)

-- | "1 requirement", "3 requirements".
reqs :: Int -> String
reqs n = show n ++ (if n == 1 then " requirement" else " requirements")

done :: River -> Bool
done = null . rvOpenSlots

-- | Requirements still open today (0) or after the i-th quarter ahead.
openAt :: River -> Int -> Int
openAt r i = case drop i (rvOpen r) of
  x : _ -> x
  [] -> length (rvOpenSlots r)

-- | Everything counted by the end: what is held plus every unit planned.
finalUnits :: River -> Double
finalUnits r = rvEarned r + sum (map sliceUnits (rvSlices r))

-- ---------------------------------------------------------------------------------------------------------
-- Header

header :: RoadPage -> [Element]
header p =
  [ text margin 46 9 True faint "start" "FOOTHILL COLLEGE  ·  PATH TO YOUR DEGREE"
  , text margin 78 26 True ink "start" (rvProgram a) ]
  ++ [text margin (96 + 14 * fromIntegral k) 12.5 False ink "start" s | (k, s) <- zip [0 :: Int ..] headline]
  ++ [text margin 132 11.5 True teal "start" s | Just s <- [register]]
  ++ [text margin 148 9 False muted "start" "Violet boxes show what changes if Foothill accepts UCSC credit: + added, − not needed."]
  where
    a = rpAsIs p
    b = rpIf p
    teal = "#0F6B73"
    na = length (rvOpenSlots a)
    nb = length (rvOpenSlots b)
    stillOpen = reqs na ++ " still open " ++ rvFinish a
    -- one or two lines
    headline = case (done a, done b) of
      (True, True)
        | rvFinish a == rvFinish b -> [rvFinish a ++ " either way: accepting UCSC credit does not move the finish."]
        | otherwise -> ["Finish " ++ rvFinish a ++ " as things stand,", "or " ++ rvFinish b ++ " if Foothill accepts UCSC credit."]
      (False, False)
        | na == nb -> [stillOpen ++ " either way."]
        | otherwise -> [stillOpen ++ " as things stand,", "or " ++ show nb ++ " if Foothill accepts UCSC credit."]
      (False, True) -> [stillOpen ++ " as things stand,", "or finish " ++ rvFinish b ++ " if Foothill accepts UCSC credit."]
      (True, False) -> ["Finish " ++ rvFinish a ++ " as things stand,", "or " ++ reqs nb ++ " still open " ++ rvFinish b ++ " if Foothill accepts UCSC credit."]
    firstQuarter r = case rvSlices r of
      s : _ -> map fst (scCourses s)
      [] -> []
    common = firstQuarter a `intersect` firstQuarter b
    register = case common of
      [] -> Nothing
      [c] -> Just ("Register now: " ++ c ++ ". It is in every plan.")
      cs -> Just ("Register now: " ++ intercalate " and " cs ++ ". They are in every plan.")

-- ---------------------------------------------------------------------------------------------------------
-- Boxes and lanes: one structure, drawn the same way in both lanes

-- | How a box looks.
data Look = Planned | Projected | Added | Dropped | Anchor | Goal deriving (Eq)

data Box = Box
  { bxLabel :: String
  , bxSub :: String
  , bxLook :: Look
  , bxWide :: Bool     -- ^ fills the lane, for today and the degree
  }

-- | Width of each box in a lane of the given width holding n boxes.
boxW :: Double -> Int -> Double
boxW w n = min 78 ((w - 6 * fromIntegral (n - 1)) / fromIntegral (max 1 n))

-- | Left edge of the k-th box of n.
boxX :: Double -> Double -> Int -> Int -> Double
boxX x w n k = x + fromIntegral k * (boxW w n + 6)

boxH :: Double
boxH = 40

-- | The boxes of one row of one lane.
lane :: (String, String) -> Double -> Double -> Double -> [Box] -> [Element]
lane (strong, tint) x w y boxes = concat [one k b | (k, b) <- zip [0 ..] boxes]
  where
    n = length boxes
    one k b
      | bxWide b = [rect x y w boxH 6 fill stroke dashed sw, text (x + w / 2) (y + (if null (bxSub b) then 24 else 18)) wideSize True labelColour "middle" (bxLabel b)]
                   ++ [text (x + w / 2) (y + 31) 8.5 False subColour "middle" (bxSub b) | not (null (bxSub b))]
      | otherwise =
          let bw = boxW w n
              cx = boxX x w n k
              narrow = bw < 60
              (l1, l2, l2IsSub) = if narrow then split (bxLabel b) (bxSub b) else (bxLabel b, bxSub b, True)
              longest = maximum (1 : map length (l1 : [l2 | not l2IsSub]))
              -- capitals and bold run wide in DejaVu Sans, so size for 0.62 em a character and 3 pt each side
              size = min 10 ((bw - 6) / (fromIntegral longest * 0.62))
              bold = bxLook b `elem` [Planned, Added]
          in [ rect cx y bw boxH 5 fill stroke dashed sw
             , text (cx + bw / 2) (y + (if narrow then 17 else 18)) size bold labelColour "middle" l1
             , if l2IsSub then text (cx + bw / 2) (y + (if narrow then 30 else 31)) 8.5 False subColour "middle" l2
               else text (cx + bw / 2) (y + 30) size bold labelColour "middle" l2 ]
      where
        -- in a narrow box a label of two words goes on two lines, and the units are left out; a label of one
        -- word keeps its sub-line
        split label sub = case break (== ' ') (reverse label) of
          (rw, ' ' : rest) -> (reverse rest, reverse rw, False)
          _ -> (label, sub, True)
        (fill, stroke, dashed, sw) = case bxLook b of
          Planned -> (tint, strong, False, 1.2)
          Projected -> (paleFill, faint, True, 1.2)
          Added -> (violetTint, violet, False, 1.2)
          Dropped -> ("#FFFFFF", violet, True, 1.2)
          Anchor -> (ink, ink, False, 1)
          Goal -> (tint, strong, False, 2)
        labelColour = case bxLook b of
          Anchor -> "#FFFFFF"
          Goal -> strong
          Dropped -> violet
          _ -> ink
        subColour = if bxLook b == Anchor then "#FFFFFF" else muted
        wideSize = if bxLook b == Anchor then 10.5 else 12

-- | A bar of the requirements met so far and the number still open: the same in both lanes. The number goes
-- under the bar, or beside it where there is no room beneath.
tally :: Bool -> Double -> Double -> Double -> String -> Int -> Int -> [Element]
tally beside x y w colour total left =
  [ bar x y w 5 rule, bar x y (w * fraction) 5 colour
  , if beside then text (x + w + 6) (y + 5) 8.5 False muted "start" label else text x (y + 16) 8.5 False muted "start" label ]
  where
    fraction = if total <= 0 then 1 else max 0 (min 1 (1 - fromIntegral left / fromIntegral total))
    label = show left ++ " left"

units :: Double -> String
units u = whole u ++ (if round u == (1 :: Int) then " unit" else " units")

-- ---------------------------------------------------------------------------------------------------------
-- The ladder

ladder :: RoadPage -> [Element]
ladder p = headings ++ rungs ++ todayRow ++ concat (zipWith quarterRow [1 ..] quarters) ++ doneRow
  where
    a = rpAsIs p
    b = rpIf p
    cs@(strong, _) = colours a
    chipsX = margin + labelW
    altX = chipsX + mainW + gap
    altW = margin + 540 - altX
    top = 174
    quarters = rvSlices a
    rows = length quarters + 2
    -- rows tighten to keep the page whole, but never to less than a box and a gap for the arrow
    step = min 76 ((716 - boxH - top) / fromIntegral (max 1 (rows - 1)))
    rowY i = top + step * fromIntegral (i :: Int)
    total0 = openAt a 0
    named s = map fst (scCourses s)

    headings =
      [ text chipsX 164 9 True ink "start" "AS THINGS STAND"
      , text altX 164 9 True violet "start" "IF UCSC CREDIT COUNTS" ]

    -- the left lane's boxes for a quarter
    mainBoxes s = [Box c (units u) (if scProjected s then Projected else Planned) False | (c, u) <- scCourses s]
                  ++ [Box "electives" (units (scOther s)) Projected False | scOther s > 0]

    -- the right lane's boxes for a quarter: the classes only the scenario takes, then the classes only the
    -- left lane takes, each where its own plan has it; a class both take is drawn once, on the left. More than
    -- four boxes would be too narrow to read, so the rest are counted.
    takenA = concatMap named quarters
    takenB = concatMap named (rvSlices b)
    altBoxes s sb = squeeze
      ([Box ("+ " ++ c) (units u) Added False | Just x <- [sb], (c, u) <- scCourses x, c `notElem` takenA]
       ++ [Box "+ free" "electives" Added False | Just x <- [sb], scOther x - scOther s > 0]
       ++ [Box ("− " ++ c) (units u) Dropped False | (c, u) <- scCourses s, c `notElem` takenB]
       ++ [Box "− free" "electives" Dropped False | scOther s - maybe 0 scOther sb > 0])
    squeeze bs
      | length bs <= 4 = bs
      | otherwise = take 3 bs ++ [Box ("+" ++ show (length bs - 3) ++ " more") "" Dropped False]

    -- where each named class sits: (id, row, centre x)
    placed = [ (c, i, boxX chipsX mainW (length bs) k + boxW mainW (length bs) / 2)
             | (i, s) <- zip [1 ..] quarters, let bs = mainBoxes s, (k, bx) <- zip [0 ..] bs, let c = bxLabel bx, c /= "electives" ]
    rungs = concat
      [ [ el "line" [("x1", num xa), ("y1", num (rowY ia + boxH)), ("x2", num xb), ("y2", num (rowY ib - 6)), ("stroke", ink), ("stroke-width", "1.4")] []
        , el "polygon" [("points", unwords [num xb ++ "," ++ num (rowY ib), num (xb - 3.5) ++ "," ++ num (rowY ib - 6), num (xb + 3.5) ++ "," ++ num (rowY ib - 6)]), ("fill", ink)] [] ]
      | (ca, cb) <- rvLadder a
      , (c1, ia, xa) <- placed, c1 == ca
      , (c2, ib, xb) <- placed, c2 == cb, ib == ia + 1 ]

    todayRow =
      let y = rowY 0
          gained = rvEarned b - rvEarned a
      in [text margin (y + 24) 10 True ink "start" "Today"]
         ++ lane cs chipsX mainW y [Box (whole (rvEarned a) ++ " units earned today") (reqs total0 ++ " to go") Anchor True]
         ++ (if gained > 0
               then lane cs altX altW y [Box ("+ " ++ whole gained ++ " units from UCSC") (intercalate " · " (rvAccepted b)) Added True]
                    ++ tally True altX (y + 46) 60 violet total0 (openAt b 0)
               else [])

    quarterRow i s =
      let y = rowY i
          (season, rest) = break (== ' ') (scQuarter s)
          sb = case drop (i - 1) (rvSlices b) of
            x : _ -> Just x
            [] -> Nothing
          boxes = altBoxes s sb
          shown = sb /= Nothing && (not (null boxes) || openAt b i /= openAt a i)
      in [ text margin (y + 14) 10 True ink "start" season
         , text margin (y + 26) 9 False muted "start" (drop 1 rest) ]
         ++ tally False margin (y + 32) 50 strong total0 (openAt a i)
         ++ lane cs chipsX mainW y (mainBoxes s)
         ++ lane cs altX altW y boxes
         ++ (if shown then tally True altX (y + 46) 60 violet total0 (openAt b i) else [])

    -- the end of a lane: a degree, or what is still open
    ending r look openLook =
      if done r
        then Box ("Degree · " ++ rvFinish r) (whole (finalUnits r) ++ " units · 90 needed") look True
        else Box ("Not done " ++ rvFinish r) (reqs (length (rvOpenSlots r)) ++ " open") openLook True

    doneRow =
      let y = rowY (length quarters + 1)
      in [text margin (y + 24) 10 True ink "start" (if done a then "Done" else "Not done")]
         ++ lane cs chipsX mainW y [ending a Goal Projected]
         ++ (if rvFinish b /= rvFinish a || length (rvOpenSlots b) /= length (rvOpenSlots a)
               then lane cs altX altW y [ending b Added Dropped]
               else [])

-- ---------------------------------------------------------------------------------------------------------
-- Footer

footer :: RoadPage -> [Element]
footer p =
  [ text margin y 8 False muted "start" s | (y, s) <- zip [730, 741, 752, 763, 774] notes ]
  where
    notes =
      [ "Solid boxes are planned from Foothill's Winter and Spring 2027 schedules; dashed boxes are a forecast."
      , "Later quarters assume Foothill offers what it did in the same quarter of an earlier year (Falls: Fall 2025)."
      , "Each quarter takes at most " ++ whole (rpCap p) ++ " units, picking the classes that meet the most requirements over the next two quarters."
      , "A line joins a class to what it unlocks next quarter. The bar under each quarter shows requirements met so far."
      , "Violet is a scenario: Foothill has not ruled on UCSC credit. A class both readings take is drawn once, on the left." ]
