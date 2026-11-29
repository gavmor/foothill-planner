-- | The one-page brief as SVG, laid out as a decision map rather than a table: one safe move today, a fork
-- whose branch Foothill's UCSC ruling decides, and what actually sets each program's finish line.
-- Built with the @xml@ package; rasterise it with rsvg-convert.
--
-- Colour does work: teal is the safe move, terracotta and cobalt are the two programs (they appear only where
-- the programs diverge), vermilion is reserved for scarce seats and placement checks. Solid is established
-- (today's audit); dashed is assumed (UCSC credit accepted, projections).
--
-- Layout is fixed coordinates on a letter portrait page (816 x 1056); nothing is measured, so labels are
-- clipped to fit and the test suite checks nothing falls outside the page.
module BriefSvg (renderBrief) where

import Data.Char (isDigit)
import Data.List (intercalate)
import Text.XML.Light

import Brief
import Route (RouteFloor (..), quarterLabel)
import SvgKit

pageW, pageH, margin :: Double
pageW = 816
pageH = 1056
margin = 40

ink, muted, faint, paper, rule, taken :: String
ink = "#1C242B"
muted = "#52606D"
faint = "#8A94A0"
paper = "#FAF9F6"
rule = "#E3E0D9"
taken = "#3B4652"

teal, alert :: String
teal = "#0F6B73"
alert = "#D93829"

-- | Strong colour and tint for the n-th program: terracotta, then cobalt.
programColour :: Int -> (String, String)
programColour i = [("#C2592B", "#FDF2EC"), ("#2B5EA7", "#EEF4FC")] !! (i `mod` 2)

renderBrief :: Brief -> String
renderBrief b = ppTopElement root
  where
    root = el "svg"
      [ ("xmlns", "http://www.w3.org/2000/svg")
      , ("viewBox", unwords ["0", "0", num pageW, num pageH])
      , ("width", num pageW), ("height", num pageH)
      , ("font-family", "DejaVu Sans, Helvetica, Arial, sans-serif") ]
      (background : header b ++ hero b ++ fork b ++ finish b ++ colophon b)
    background = el "rect" [("x", "0"), ("y", "0"), ("width", num pageW), ("height", num pageH), ("fill", paper)] []

-- ---------------------------------------------------------------------------------------------------------
-- Drawing helpers

text :: Double -> Double -> Double -> Bool -> String -> String -> String -> Element
text x y size bold fill anchor s =
  txt ([("x", num x), ("y", num y), ("font-size", num size), ("fill", fill), ("text-anchor", anchor)]
        ++ [("font-weight", "bold") | bold]) s

-- | A rounded box; dashed when what it holds is assumed rather than established.
box :: Double -> Double -> Double -> Double -> String -> String -> Bool -> Double -> Element
box x y w h fill stroke dashed sw = el "rect"
  ([ ("x", num x), ("y", num y), ("width", num w), ("height", num h), ("rx", "8"), ("fill", fill), ("stroke", stroke), ("stroke-width", num sw) ]
   ++ [("stroke-dasharray", "5 4") | dashed]) []

flat :: Double -> Double -> Double -> Double -> String -> Element
flat x y w h fill = el "rect" [("x", num x), ("y", num y), ("width", num w), ("height", num h), ("fill", fill)] []

-- | A small filled label with centred text.
pill :: Double -> Double -> Double -> String -> String -> String -> [Element]
pill x y w fill textFill label =
  [ el "rect" [("x", num x), ("y", num y), ("width", num w), ("height", "17"), ("rx", "8.5"), ("fill", fill)] []
  , text (x + w / 2) (y + 12) 9.5 True textFill "middle" label ]

pillWidth :: String -> Double
pillWidth s = 18 + 6.1 * fromIntegral (length s)

units :: Double -> String
units u = show n ++ (if n == 1 then " unit" else " units") where n = round u :: Int

ints :: String -> [Int]
ints s = [read w | w <- words s, not (null w), all isDigit w]

-- | "12 of 40 seats open" -> Just (12, 40)
seatCounts :: String -> Maybe (Int, Int)
seatCounts s = case ints s of
  open : total : _ -> Just (open, total)
  _ -> Nothing

-- | Three in ten seats left or fewer.
scarce :: Card -> Bool
scarce c = case seatCounts (cdSeats c) of
  Just (open, total) -> total > 0 && fromIntegral open / (fromIntegral total :: Double) <= 0.3
  Nothing -> False

-- | A bar for the seats: dark is taken, colour is what is left.
seatBar :: Double -> Double -> Double -> Double -> Card -> [Element]
seatBar x y w h c = case seatCounts (cdSeats c) of
  Just (open, total) | total > 0 ->
    let left = w * fromIntegral (max 0 (min total open)) / fromIntegral total
    in [flat x y w h taken, flat (x + w - left) y left h (if scarce c then alert else teal)]
  _ -> []

seatLabel :: Card -> String
seatLabel c = case seatCounts (cdSeats c) of
  Just (open, total) -> show (max 0 open) ++ " / " ++ show total ++ " left"
  Nothing -> cdSeats c

-- | The waitlist as a short tail: how many spots, or that it is full. Empty when the section lists none.
waitlistLabel :: Card -> String
waitlistLabel c = case ints (cdWaitlist c) of
  [] -> ""
  0 : _ -> "waitlist full"
  n : _ -> "+" ++ show n ++ " waitlist spots"

-- | Cut to at most n characters, ending in an ellipsis when shortened.
clip :: Int -> String -> String
clip n s | length s <= n = s
         | otherwise = take (n - 1) s ++ "…"

charsFor :: Double -> Double -> Int
charsFor w size = max 6 (floor (w / (size * 0.56)))

hline :: Double -> Element
hline y = el "line" [("x1", num margin), ("y1", num y), ("x2", num (pageW - margin)), ("y2", num y), ("stroke", rule), ("stroke-width", "1")] []

-- ---------------------------------------------------------------------------------------------------------
-- Header and band 1: lock this in today

header :: Brief -> [Element]
header b =
  [ text margin 44 10.5 True faint "start" "WINTER 2027  ·  FOOTHILL COLLEGE  ·  REGISTRATION MAP"
  , text margin 88 28 True ink "start" ("Register for " ++ intercalate " and " (map cdId (briefNow b)) ++ " now.")
  , text margin 112 12.5 False muted "start" "One class is safe today. The next depends on a ruling you are waiting for. Your finish depends on the program." ]

bandLabel :: Double -> String -> String -> [Element]
bandLabel y n label = [text margin y 11 True teal "start" (n ++ "   " ++ label)]

hero :: Brief -> [Element]
hero b = bandLabel 152 "1" "LOCK THIS IN TODAY"
  ++ [text (pageW - margin) 152 9.5 False faint "end" "Seat counts as of Nov 27; they change daily."]
  ++ concatMap card (briefNow b)
  where
    plans = 2 * length (briefWinter b)
    top = 164
    w = pageW - 2 * margin
    h = 112
    card c =
      [ box margin top w h "#FFFFFF" teal False 2 ]
      ++ pill (margin + 20) (top + 14) (pillWidth label) teal "#FFFFFF" label
      ++ [ text (margin + 20) (top + 58) 26 True ink "start" (cdId c)
         , text (margin + 20) (top + 78) 13 False muted "start" (cdTitle c ++ "  ·  " ++ units (cdUnits c))
         , text (margin + 20) (top + 98) 12 False ink "start" (cdWhen c ++ "  ·  CRN " ++ cdCrn c)
         , text (pageW - margin - 20) (top + 42) 22 True (if scarce c then alert else ink) "end" (seatLabel c) ]
      ++ seatBar (pageW - margin - 20 - 250) (top + 52) 250 12 c
      ++ [ text (pageW - margin - 20) (top + 86) 10.5 False muted "end" (waitlistLabel c) | not (null (waitlistLabel c)) ]
      where label = "SAFE IN ALL " ++ show plans ++ " PLANS"

-- ---------------------------------------------------------------------------------------------------------
-- Band 2: the fork

-- | Programs whose Winter picks are the same on today's audit, grouped; a group shares one card.
asIsGroups :: [ProgramRow] -> [[ProgramRow]]
asIsGroups = foldl add []
  where
    add groups r = case break (\g -> same g r) groups of
      (before, g : after) -> before ++ [g ++ [r]] ++ after
      _ -> groups ++ [[r]]
    same (a : _) r = map cdId (prAsIs a) == map cdId (prAsIs r)
    same [] _ = False

fork :: Brief -> [Element]
fork b =
  bandLabel 316 "2" "YOUR SECOND WINTER CLASS DEPENDS ON A RULING"
  ++ [ box margin 326 (pageW - 2 * margin) 26 "#FFFFFF" faint True 1
     , text (pageW / 2) 343 10.5 True muted "middle" "FOOTHILL'S UCSC RULING  ·  up to 45 days to arrive  ·  decides which branch you are on" ]
  ++ [ text margin 378 10 True ink "start" "IF NOT ACCEPTED  ·  today's audit"
     , text rightX 378 10 True muted "start" "IF ACCEPTED  ·  assumed equivalents"
     , flat margin 384 leftW 2 ink
     , el "line" [("x1", num rightX), ("y1", "385"), ("x2", num (pageW - margin)), ("y2", "385"), ("stroke", muted), ("stroke-width", "2"), ("stroke-dasharray", "5 4")] [] ]
  ++ concat (zipWith leftCard [0 ..] groups)
  ++ concat (zipWith rightCard [0 ..] (briefWinter b))
  ++ springNote b
  where
    groups = asIsGroups (briefWinter b)
    leftW = 250
    rightX = 320
    rightW = (pageW - margin - rightX - 20) / 2
    cardTop = 394
    springTop = cardTop + 160 + 14
    nGroups = length groups
    leftCardW = (leftW - 12 * fromIntegral (nGroups - 1)) / fromIntegral (max 1 nGroups)
    leftCardX i = margin + fromIntegral (i :: Int) * (leftCardW + 12)
    colourOf name = case lookup name (zip (map prProgram (briefWinter b)) [0 ..]) of
      Just i -> programColour i
      Nothing -> (ink, "#FFFFFF")

    leftCard i group = case group of
      [] -> []
      first : _ -> case prAsIs first of
        [] -> [text (leftCardX i + 14) (cardTop + 40) 12 False faint "start" "nothing extra"]
        cards -> concat [winterCard (leftCardX i) cardTop leftCardW Nothing False c | c <- cards] ++ springBoxes i group

    -- under a shared card the programs split: one Spring box each, side by side
    springBoxes i group =
      text (leftCardX i + leftCardW / 2) (springTop + 8) 9.5 False muted "middle" "then choose your program"
        : concat [ springBox (leftCardX i + fromIntegral j * (leftCardW / fromIntegral (length group))) (springTop + 14)
                     (leftCardW / fromIntegral (length group) - 4) False (prProgram r) (colourOf (prProgram r)) (springFor r False)
                 | (j, r) <- zip [0 :: Int ..] group ]

    rightCard i r =
      let x = rightX + fromIntegral (i :: Int) * (rightW + 20)
      in concat [winterCard x cardTop rightW (Just (prProgram r, colourOf (prProgram r))) True c | c <- prUcsc r]
         ++ [text (x + rightW / 2) (springTop + 8) 9.5 False muted "middle" "then Spring"]
         ++ springBox x (springTop + 14) rightW True (prProgram r) (colourOf (prProgram r)) (springFor r True)

    springFor r ucsc = case [s | s <- briefSpring b, prProgram s == prProgram r] of
      s : _ -> if ucsc then prUcsc s else prAsIs s
      [] -> []

-- | One Winter course with everything registration asks for, and how scarce it is.
winterCard :: Double -> Double -> Double -> Maybe (String, (String, String)) -> Bool -> Card -> [Element]
winterCard x y w tag dashed c =
  [ box x y w 160 "#FFFFFF" (maybe ink (fst . snd) tag) dashed 1.5 ]
  ++ maybe [] (\(name, (strong, _)) -> pill (x + 12) (y + 9) (pillWidth name) strong "#FFFFFF" name) tag
  ++ [ text (x + 14) (y + 50) 17 True ink "start" (cdId c)
     , text (x + w - 14) (y + 50) 10.5 False muted "end" (units (cdUnits c))
     , text (x + 14) (y + 66) 10.5 False muted "start" (clip (charsFor (w - 28) 10.5) (cdTitle c))
     , text (x + 14) (y + 80) 10 False ink "start" (clip (charsFor (w - 28) 10) (cdWhen c))
     , text (x + 14) (y + 94) 10.5 True ink "start" ("CRN " ++ cdCrn c) ]
  ++ seatBar (x + 14) (y + 104) (w - 28) 9 c
  ++ [ text (x + 14) (y + 128) 12 True (if scarce c then alert else ink) "start" (seatLabel c) ]
  ++ [ text (x + w - 14) (y + 128) 9.5 False muted "end" (waitlistLabel c) | not (null (waitlistLabel c)) ]
  ++ (if cdCheck c then pill (x + 14) (y + 136) (pillWidth "! Placement check") alert "#FFFFFF" "! Placement check" else [])

-- | A calm preview of Spring: course ids and units only.
springBox :: Double -> Double -> Double -> Bool -> String -> (String, String) -> [Card] -> [Element]
springBox x y w dashed name (strong, tint) cards =
  [ box x y w 90 tint strong dashed 1
  , flat (x + 1) (y + 1) (w - 2) 4 strong
  , text (x + 10) (y + 20) 9 True muted "start" (clip (charsFor (w - 20) 9) (if w < 150 then name else name ++ "  ·  Spring"))
  ]
  ++ concat [ text (x + 10) (y + 38 + 16 * fromIntegral i) 11 True ink "start" (cdId c ++ "  " ++ show (round (cdUnits c) :: Int) ++ "u")
              : [text (x + w - 10) (y + 38 + 16 * fromIntegral i) 11 True alert "end" "!" | cdCheck c]
            | (i, c) <- zip [0 :: Int ..] (take 3 cards) ]
  ++ [text (x + 10) (y + 38) 10 False faint "start" "—" | null cards]

-- | One line, only when it is true: every Spring section is wide open.
springNote :: Brief -> [Element]
springNote b
  | not (null cards) && all full cards =
      [text margin 684 9.5 False muted "start" "Spring sections are all 100% open right now, so their seat counts and registration numbers are left out."]
  | otherwise = []
  where
    cards = concatMap (\r -> prAsIs r ++ prUcsc r) (briefSpring b)
    full c = case seatCounts (cdSeats c) of
      Just (open, total) -> total > 0 && open == total
      Nothing -> False

-- ---------------------------------------------------------------------------------------------------------
-- Band 3: what sets the finish line

finish :: Brief -> [Element]
finish b =
  bandLabel 718 "3" "WHAT SETS YOUR FINISH LINE"
  ++ [text margin 736 10.5 False muted "start" sub]
  ++ [text (x0 + colW * (fromIntegral j + 0.5)) 764 10.5 True muted "middle" (quarterLabel j) | j <- [0 .. nQ - 1]]
  ++ concat (zipWith rowFor [0 ..] (briefRoutes b))
  where
    finishes = map (rfFinish . rrFloor) (briefRoutes b)
    sub = case (finishes, briefRoutes b) of
      (f : rest, r : _) | all (== f) rest ->
        "Both reach " ++ f ++ " on today's audit (" ++ show (round (rrUnitsLeft r) :: Int) ++ " units left at "
          ++ show (round (briefCap b) :: Int) ++ " a quarter), for different reasons."
      _ -> "Earliest possible finish on today's audit, and what holds each one."
    nQ = max 1 (maximum (0 : map (rfQuarters . rrFloor) (briefRoutes b)))
    labelW = 130
    x0 = margin + labelW
    colW = (pageW - margin - x0) / fromIntegral nQ
    rowTop = 776
    rowStep = 108
    rowFor :: Int -> RouteRow -> [Element]
    rowFor i r =
      let y = rowTop + rowStep * fromIntegral i
          f = rrFloor r
          (strong, tint) = programColour i
          chainBinds = rfChainQuarters f == rfQuarters f
          chip j c = [ box (x0 + colW * fromIntegral j + 3) y (colW - 6) 26 (if chainBinds then strong else tint) strong False 1
                     , text (x0 + colW * (fromIntegral j + 0.5)) (y + 17) 10.5 True (if chainBinds then "#FFFFFF" else strong) "middle" c ]
          unitW = maybe 0 (\q -> colW * fromIntegral q - 6) (rfUnitQuarters f)
          note
            | chainBinds && rfChainQuarters (rrFloorUcsc r) == rfChainQuarters f =
                "Chain-locked: " ++ show (rfChainQuarters f) ++ " sequential courses set the pace, even if UCSC credit counts."
            | chainBinds =
                "Chain-locked today; UCSC credit could shorten the chain to " ++ show (rfChainQuarters (rrFloorUcsc r)) ++ " quarters."
            | otherwise =
                "Unit-bound: the chain is only " ++ show (rfChainQuarters f) ++ " quarters; more credit or heavier quarters could pull the finish earlier."
      in [ hline (y - 12)
         , flat margin (y + 2) 5 22 strong
         , text (margin + 14) (y + 18) 13 True ink "start" (rrProgram r)
         , text (margin + 14) (y + 36) 10 False muted "start" (units (rrUnitsLeft r) ++ " to go") ]
         ++ concat (zipWith chip [0 :: Int ..] (rfChain f))
         ++ [box (x0 + 3) (y + 36) unitW 22 tint strong True 1.2 | unitW > 0]
         ++ [text (x0 + 12) (y + 51) 10 False muted "start" (units (rrUnitsLeft r) ++ " left ÷ " ++ show (round (briefCap b) :: Int) ++ " a quarter") | unitW > 0]
         ++ [ text (x0 + colW * fromIntegral (rfQuarters f) - 3) (y + 76) 11.5 True ink "end" ("Earliest finish: " ++ rfFinish f)
            , text x0 (y + 94) 10 True strong "start" note ]

-- ---------------------------------------------------------------------------------------------------------
-- Colophon

colophon :: Brief -> [Element]
colophon b =
  [ text margin y0 9 False muted "start" "Sources: Degree Works audit (Oct 24, 41 of 90 units); Foothill schedule, Winter and Spring 2027 (seats Nov 27);"
  , text margin (y0 + 12) 9 False muted "start" "23 UCSC courses Foothill's Transfer Equivalency System has matched (assumed, not ruled)."
  , text margin (y0 + 24) 9 False muted "start" ("Assumptions: " ++ show (round (briefCap b) :: Int) ++ " units a quarter; no summers; every course in a chain is offered every quarter.")
  , text margin (y0 + 36) 9 False muted "start" "Finish floors use today's audit; UCSC credit is not applied to the units floor."
  , text margin (y0 + 48) 9 False muted "start" "Seat bars: dark is taken, colour is what is left. Solid lines are established; dashed lines are assumed." ]
  where y0 = pageH - 66
