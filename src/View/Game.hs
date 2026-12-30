module View.Game where

import Control.Monad (when)
import Data.Char (toLower)
import Data.Function (on)
import Data.List (groupBy)
import Data.Maybe (isJust)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import View.Attr (dataAttr)
import WaxBall.Game
  ( BasesState (..),
    HalfInning (..),
    Log (..),
    Player (..),
    StrikeAction (..),
  )

-- A season's game being replayed. Back returns #game-shell to the dashboard or
-- to the season's schedule, wherever the replay was opened from.
data Replay = Replay
  { replaySeason :: Int,
    replayGame :: Int,
    replayFromDashboard :: Bool,
    replayAway :: String,
    replayHome :: String
  }

gameViewUrl :: Bool -> Int -> Int -> Int -> String
gameViewUrl fromDashboard seasonId gameNum step =
  "/game-view?season="
    ++ show seasonId
    ++ "&game="
    ++ show gameNum
    ++ "&step="
    ++ show step
    ++ (if fromDashboard then "&dashboard" else "")

replayBackUrl :: Replay -> String
replayBackUrl replay
  | replayFromDashboard replay = "/game-frame"
  | otherwise = "/seasons/" ++ show (replaySeason replay) ++ "/games"

-- Jump the viewer to `step`, swapping only the board and controls so the log keeps its scroll.
stepTo :: Replay -> Int -> H.Attribute
stepTo replay step =
  Htmx.hxGet (stringValue (gameViewUrl (replayFromDashboard replay) (replaySeason replay) (replayGame replay) step))
    <> Htmx.hxTarget (stringValue "#game-board")
    <> Htmx.hxSelect (stringValue "#game-board")
    <> dataAttr "hx-select-oob" "#game-viewer-controls"
    <> Htmx.hxSwap (stringValue "outerHTML")

-- The game viewer: a completed game replayed pitch-by-pitch. The board shows the
-- snapshot at `step` in the (chronological) log; Prev/Next/jump controls
-- re-request /game-view with a new step. Loaded into the dashboard's #game-shell.
gameViewerHtml :: Replay -> [Log] -> Int -> Html
gameViewerHtml replay logs rawStep =
  H.div ! A.id (stringValue "game-viewer") $
    if null logs
      then
        H.p
          ! A.class_ (stringValue "game-log-empty")
          $ H.toHtml "No pitches recorded for this game."
      else do
        let lastIdx = length logs - 1
            step = max 0 (min rawStep lastIdx)
            isFinal = step == lastIdx
            currentLog = logs !! step

        -- Title + navigation controls
        H.div
          ! A.class_ (stringValue "game-viewer-controls")
          ! A.id (stringValue "game-viewer-controls")
          $ do
            stepButton replay "Prev" (step - 1) (step > 0)
            H.span ! A.class_ (stringValue "game-viewer-position") $
              H.toHtml $
                "Pitch " ++ show (step + 1) ++ " / " ++ show (length logs)
            stepButton replay "Next" (step + 1) (step < lastIdx)
            H.button
              ! A.class_ (stringValue "btn-secondary")
              ! Htmx.hxGet (stringValue (replayBackUrl replay))
              ! Htmx.hxTarget (stringValue "#game-shell")
              ! Htmx.hxSwap (stringValue "innerHTML")
              $ H.toHtml "Back"

        gameViewerBody replay logs step currentLog isFinal

-- A Prev/Next control. When `enabled`, it moves the viewer to `targetStep`;
-- otherwise it renders as a disabled button (at the start/end of the log).
-- The id lets htmx keep focus on the button across swaps.
stepButton :: Replay -> String -> Int -> Bool -> Html
stepButton replay label targetStep enabled =
  if enabled
    then stepBtn ! stepTo replay targetStep $ H.toHtml label
    else stepBtn ! A.disabled (stringValue "disabled") $ H.toHtml label
  where
    stepBtn =
      H.button
        ! A.class_ (stringValue "btn-secondary")
        ! A.id (stringValue ("game-viewer-" ++ Prelude.map toLower label))

-- The board (left) and clickable log (right) for the viewer.
gameViewerBody :: Replay -> [Log] -> Int -> Log -> Bool -> Html
gameViewerBody replay logs step currentLog isFinal =
  H.div ! A.class_ (stringValue "game-frame") $
    H.div ! A.class_ (stringValue "game-flex") $ do
      H.div
        ! A.class_ (stringValue "game-main")
        ! A.id (stringValue "game-board")
        ! dataAttr "behavior" "scroll-active"
        ! dataAttr "step" (show step)
        $ do
          lineScoreHtml replay logs step
          gameBoardFromLog currentLog isFinal

      -- Game log: every pitch is clickable to jump the board to that snapshot.
      H.div ! A.class_ (stringValue "game-log game-side") $ do
        H.h3
          ! A.class_ (stringValue "game-log-title")
          $ H.toHtml "Game Log"
        H.div
          ! A.class_ (stringValue "log-entries")
          $ renderLog replay step logs

finalResultText :: Log -> String
finalResultText logEntry
  | homeScore_ logEntry > awayScore_ logEntry = "Home Wins"
  | awayScore_ logEntry > homeScore_ logEntry = "Away Wins"
  | otherwise = "Tie Game"

-- A half-inning's run of consecutive log entries, tagged with log indices.
data HalfLog = HalfLog
  { halfInningNum :: Int,
    halfSide :: HalfInning,
    halfFirstStep :: Int,
    halfEntries :: [Log]
  }

halfLogs :: [Log] -> [HalfLog]
halfLogs logs =
  [ HalfLog (inning_ l) (halfInning_ l) i (Prelude.map snd grp)
  | grp@((i, l) : _) <- groupBy ((==) `on` (halfKey . snd)) (zip [0 ..] logs)
  ]
  where
    halfKey l = (inning_ l, halfInning_ l)

battingScore :: HalfInning -> Log -> Int
battingScore Top = awayScore_
battingScore Bottom = homeScore_

-- Runs scored in each half-inning, given the score before it.
halfRuns :: [HalfLog] -> [Int]
halfRuns hs = zipWith runs (Nothing : Prelude.map (Just . last . halfEntries) hs) hs
  where
    runs before h = battingScore (halfSide h) (last (halfEntries h)) - maybe 0 (battingScore (halfSide h)) before

isHit :: StrikeAction -> Bool
isHit a = a `elem` [HitSingle, HitDouble, HitTriple, HomeRun]

-- The classic line score as of `step`: runs per inning, then R, H, E. Each
-- inning cell jumps the board to the first pitch of that half-inning.
lineScoreHtml :: Replay -> [Log] -> Int -> Html
lineScoreHtml replay logs step =
  H.table ! A.class_ (stringValue "line-score") $ do
    H.thead $ H.tr $ do
      H.th ! A.class_ (stringValue "line-score-team") $ mempty
      mapM_ (H.th . H.toHtml . show) innings
      mapM_ (\c -> H.th ! A.class_ (stringValue "line-score-total") $ H.toHtml c) ["R", "H", "E"]
    H.tbody $ do
      teamRow (replayAway replay) Top awayScore_ Bottom
      teamRow (replayHome replay) Bottom homeScore_ Top
  where
    allHalves = halfLogs logs
    shownLogs = take (step + 1) logs
    shown = halfLogs shownLogs
    shownRuns = zip shown (halfRuns shown)
    current = last shown
    isFinal = step == length logs - 1
    lastInning = maximum (Prelude.map halfInningNum allHalves)
    innings = [1 .. max 9 lastInning]
    sameHalf i side h = halfInningNum h == i && halfSide h == side
    teamRow teamName side score fieldingSide =
      H.tr $ do
        H.th ! A.class_ (stringValue "line-score-team") $ H.toHtml teamName
        mapM_ (inningCell side) innings
        total (show (score (last shownLogs)))
        total (show (length [l | l <- shownLogs, halfInning_ l == side, isHit (strikeAction_ l)]))
        total (show (length [l | l <- shownLogs, halfInning_ l == fieldingSide, strikeAction_ l == FieldingError]))
    total = (H.td ! A.class_ (stringValue "line-score-total")) . H.toHtml
    inningCell side i =
      case filter (sameHalf i side) allHalves of
        h : _ ->
          H.td
            ! A.class_ (stringValue (unwords ("line-score-cell" : ["current" | sameHalf i side current])))
            ! stepTo replay (halfFirstStep h)
            $ H.toHtml (maybe "" show (lookupRuns i side))
        []
          | isFinal && i == lastInning && side == Bottom -> H.td $ H.toHtml "X"
          | otherwise -> H.td mempty
    lookupRuns i side = case [r | (h, r) <- shownRuns, sameHalf i side h] of
      r : _ -> Just r
      [] -> Nothing

-- Render the inning / diamond / batter / count from a single log snapshot.
-- `isFinal` switches the inning line to a GAME OVER banner.
gameBoardFromLog :: Log -> Bool -> Html
gameBoardFromLog logEntry isFinal = do
  H.div ! A.class_ (stringValue "game-info") $
    if isFinal
      then H.toHtml $ "GAME OVER — " ++ finalResultText logEntry
      else H.toHtml $ "Inning " ++ show (inning_ logEntry) ++ " — " ++ show (halfInning_ logEntry)

  H.div ! A.class_ (stringValue "field-row") $ do
    diamondHtml (bases_ logEntry)
    H.div ! A.class_ (stringValue "field-side") $ do
      H.div ! A.class_ (stringValue "batter-info") $
        H.toHtml $
          maybe "—" (\p -> WaxBall.Game.name p ++ " (#" ++ show (WaxBall.Game.number p) ++ ")") $
            currentBatter_ logEntry
      H.div ! A.class_ (stringValue "count") $ do
        countItem (show $ balls_ logEntry) "Balls"
        countItem (show $ strikes_ logEntry) "Strikes"
        countItem (show $ outs_ logEntry) "Outs"

countItem :: String -> String -> Html
countItem value label =
  H.div ! A.class_ (stringValue "count-item") $ do
    H.div ! A.class_ (stringValue "number") $ H.toHtml value
    H.div ! A.class_ (stringValue "label") $ H.toHtml label

-- The baseball diamond, with occupied bases highlighted from a BasesState.
diamondHtml :: BasesState -> Html
diamondHtml bs =
  H.div ! A.class_ (stringValue "diamond-container") $ do
    H.div ! A.class_ (stringValue "diamond") $ H.toHtml ""
    baseDiv "home-plate" (isJust (home bs))
    baseDiv "first-base" (isJust (first bs))
    baseDiv "second-base" (isJust (second bs))
    baseDiv "third-base" (isJust (third bs))
  where
    baseDiv cls occupied =
      H.div
        ! A.class_ (stringValue ("base " ++ cls ++ if occupied then " occupied" else ""))
        $ H.toHtml ""

-- The clickable game log: pitch entries grouped under inning separators, with
-- run-scoring plays and strikeouts visually flagged. Each entry carries the
-- previous snapshot so we can tell when a half-inning changes and how many runs
-- scored on the pitch.
renderLog :: Replay -> Int -> [Log] -> Html
renderLog replay activeStep logs =
  mapM_ renderItem (zip3 [0 ..] logs (Nothing : Prelude.map Just logs))
  where
    totalScore l = awayScore_ l + homeScore_ l
    renderItem (idx, logEntry, mPrev) = do
      when (startsNewHalfInning logEntry mPrev) $ inningSeparator logEntry
      let runsScored = totalScore logEntry - maybe 0 totalScore mPrev
          struckOut = strikeAction_ logEntry == Strikeout
      renderLogEntryAt replay activeStep idx logEntry runsScored struckOut

-- True when this entry belongs to a different half-inning than the previous one
-- (or is the very first entry), i.e. a separator should precede it.
startsNewHalfInning :: Log -> Maybe Log -> Bool
startsNewHalfInning logEntry =
  maybe True (\p -> inning_ p /= inning_ logEntry || halfInning_ p /= halfInning_ logEntry)

inningSeparator :: Log -> Html
inningSeparator logEntry =
  H.div ! A.class_ (stringValue "log-inning-sep") $
    H.toHtml $
      "Inning " ++ show (inning_ logEntry) ++ " — " ++ show (halfInning_ logEntry)

-- A clickable log entry. Clicking jumps the viewer board to this step; the entry
-- matching the current step is marked active. Run-scoring plays get a badge;
-- strikeouts get an accent border.
renderLogEntryAt :: Replay -> Int -> Int -> Log -> Int -> Bool -> Html
renderLogEntryAt replay activeStep idx logEntry runsScored struckOut =
  H.div
    ! A.class_ (stringValue entryClasses)
    ! dataAttr "step" (show idx)
    ! stepTo replay idx
    $ do
      H.div ! A.class_ (stringValue "log-entry-head") $ do
        H.div ! A.class_ (stringValue "log-entry-batter") $
          H.toHtml $
            maybe "Unknown" WaxBall.Game.name (currentBatter_ logEntry)
        H.div $ do
          renderStrikeAction (strikeAction_ logEntry)
          when (runsScored > 0)
            $ H.span
              ! A.class_ (stringValue "log-badge log-badge-run")
            $ H.toHtml
            $ "+" ++ show runsScored ++ (if runsScored == 1 then " RUN" else " RUNS")
      H.div ! A.class_ (stringValue "log-entry-score") $
        H.toHtml $
          "Score: "
            ++ show (awayScore_ logEntry)
            ++ "-"
            ++ show (homeScore_ logEntry)
            ++ " | "
            ++ show (balls_ logEntry)
            ++ "-"
            ++ show (strikes_ logEntry)
            ++ " | Outs: "
            ++ show (outs_ logEntry)
  where
    entryClasses =
      unwords $
        ["log-entry", "log-entry-clickable"]
          ++ ["active" | idx == activeStep]
          ++ ["log-entry-run" | runsScored > 0]
          ++ ["log-entry-strikeout" | struckOut]

renderStrikeAction :: StrikeAction -> Html
renderStrikeAction action = case action of
  NoAction -> H.span ! A.class_ (stringValue "log-neutral") $ H.toHtml "Ball"
  CalledStrike -> H.span ! A.class_ (stringValue "log-bad") $ H.toHtml "Strike"
  Strikeout -> H.span ! A.class_ (stringValue "log-bad") $ H.toHtml "Strikeout"
  HitSingle -> H.span ! A.class_ (stringValue "log-good") $ H.toHtml "Single"
  HitDouble -> H.span ! A.class_ (stringValue "log-good") $ H.toHtml "Double"
  HitTriple -> H.span ! A.class_ (stringValue "log-good") $ H.toHtml "Triple"
  HomeRun -> H.span ! A.class_ (stringValue "log-great") $ H.toHtml "Home Run!"
  GroundOut -> H.span ! A.class_ (stringValue "log-bad") $ H.toHtml "Ground Out"
  FlyOut -> H.span ! A.class_ (stringValue "log-bad") $ H.toHtml "Fly Out"
  PopOut -> H.span ! A.class_ (stringValue "log-bad") $ H.toHtml "Pop Out"
  FieldingError -> H.span ! A.class_ (stringValue "log-great") $ H.toHtml "Error"
  HitByPitch -> H.span ! A.class_ (stringValue "log-neutral") $ H.toHtml "HBP"
  Walk -> H.span ! A.class_ (stringValue "log-good") $ H.toHtml "Walk"
