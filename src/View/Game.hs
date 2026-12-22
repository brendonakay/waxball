module View.Game where

import Control.Monad (when)
import Data.Char (toLower)
import Data.Maybe (isJust)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import View.Attr (dataAttr)
import WaxBall.Game
  ( BasesState (..),
    Log (..),
    Player (..),
    StrikeAction (..),
  )

-- Render a data-* attribute, e.g. dataAttr "behavior" "redirect" -> data-behavior="redirect".
-- Used to declaratively wire up the TypeScript behavior islands (see ts/main.ts)
-- instead of embedding <script> tags in the HTML DSL.
-- URL for the game viewer at a specific game number and log step.
gameViewUrl :: Int -> Int -> String
gameViewUrl gameNum step =
  "/game-view?game=" ++ show gameNum ++ "&step=" ++ show step

-- Jump the viewer to `step`, swapping only the board and controls so the log keeps its scroll.
stepTo :: Int -> Int -> H.Attribute
stepTo gameNum step =
  Htmx.hxGet (stringValue (gameViewUrl gameNum step))
    <> Htmx.hxTarget (stringValue "#game-board")
    <> Htmx.hxSelect (stringValue "#game-board")
    <> dataAttr "hx-select-oob" "#game-viewer-controls"
    <> Htmx.hxSwap (stringValue "outerHTML")

-- The game viewer: a completed game replayed pitch-by-pitch. The board shows the
-- snapshot at `step` in the (chronological) log; Prev/Next/jump controls
-- re-request /game-view with a new step. Loaded into the dashboard's #game-shell.
gameViewerHtml :: Int -> [Log] -> Int -> Html
gameViewerHtml gameNum logs rawStep =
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
            stepButton gameNum "Prev" (step - 1) (step > 0)
            H.span ! A.class_ (stringValue "game-viewer-position") $
              H.toHtml $
                "Pitch " ++ show (step + 1) ++ " / " ++ show (length logs)
            stepButton gameNum "Next" (step + 1) (step < lastIdx)
            H.button
              ! A.class_ (stringValue "btn-secondary")
              ! Htmx.hxGet (stringValue "/game-frame")
              ! Htmx.hxTarget (stringValue "#game-shell")
              ! Htmx.hxSwap (stringValue "innerHTML")
              $ H.toHtml "Back to Season"

        gameViewerBody gameNum logs step currentLog isFinal

-- A Prev/Next control. When `enabled`, it moves the viewer to `targetStep`;
-- otherwise it renders as a disabled button (at the start/end of the log).
-- The id lets htmx keep focus on the button across swaps.
stepButton :: Int -> String -> Int -> Bool -> Html
stepButton gameNum label targetStep enabled =
  if enabled
    then stepBtn ! stepTo gameNum targetStep $ H.toHtml label
    else stepBtn ! A.disabled (stringValue "disabled") $ H.toHtml label
  where
    stepBtn =
      H.button
        ! A.class_ (stringValue "btn-secondary")
        ! A.id (stringValue ("game-viewer-" ++ Prelude.map toLower label))

-- The board (left) and clickable log (right) for the viewer.
gameViewerBody :: Int -> [Log] -> Int -> Log -> Bool -> Html
gameViewerBody gameNum logs step currentLog isFinal =
  H.div ! A.class_ (stringValue "game-frame") $
    H.div ! A.class_ (stringValue "game-flex") $ do
      H.div
        ! A.class_ (stringValue "game-main")
        ! A.id (stringValue "game-board")
        ! dataAttr "behavior" "scroll-active"
        ! dataAttr "step" (show step)
        $ gameBoardFromLog currentLog isFinal

      -- Game log: every pitch is clickable to jump the board to that snapshot.
      H.div ! A.class_ (stringValue "game-log game-side") $ do
        H.h3
          ! A.class_ (stringValue "game-log-title")
          $ H.toHtml "Game Log"
        H.div
          ! A.class_ (stringValue "log-entries")
          $ renderLog gameNum step logs

finalResultText :: Log -> String
finalResultText logEntry
  | homeScore_ logEntry > awayScore_ logEntry = "Home Wins"
  | awayScore_ logEntry > homeScore_ logEntry = "Away Wins"
  | otherwise = "Tie Game"

-- Render the scoreboard / inning / diamond / batter / count from a single log
-- snapshot. `isFinal` switches the inning line to a GAME OVER banner.
gameBoardFromLog :: Log -> Bool -> Html
gameBoardFromLog logEntry isFinal = do
  -- Scoreboard
  H.div ! A.class_ (stringValue "scoreboard") $ do
    H.div ! A.class_ (stringValue "score-section") $ do
      H.h3 $ H.toHtml "Away"
      H.div ! A.class_ (stringValue "score") $ H.toHtml $ show $ awayScore_ logEntry
    H.div ! A.class_ (stringValue "score-section") $ do
      H.h3 $ H.toHtml "Home"
      H.div ! A.class_ (stringValue "score") $ H.toHtml $ show $ homeScore_ logEntry

  -- Inning / Game Over
  H.div ! A.class_ (stringValue "game-info") $
    if isFinal
      then H.toHtml $ "GAME OVER — " ++ finalResultText logEntry
      else H.toHtml $ "Inning " ++ show (inning_ logEntry) ++ " — " ++ show (halfInning_ logEntry)

  -- Diamond
  diamondHtml (bases_ logEntry)

  -- Batter
  H.div ! A.class_ (stringValue "batter-info") $
    H.toHtml $
      maybe "—" (\p -> WaxBall.Game.name p ++ " (#" ++ show (WaxBall.Game.number p) ++ ")") $
        currentBatter_ logEntry

  -- Count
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
renderLog :: Int -> Int -> [Log] -> Html
renderLog gameNum activeStep logs =
  mapM_ renderItem (zip3 [0 ..] logs (Nothing : Prelude.map Just logs))
  where
    totalScore l = awayScore_ l + homeScore_ l
    renderItem (idx, logEntry, mPrev) = do
      when (startsNewHalfInning logEntry mPrev) $ inningSeparator logEntry
      let runsScored = totalScore logEntry - maybe 0 totalScore mPrev
          struckOut = strikeAction_ logEntry == Strikeout
      renderLogEntryAt gameNum activeStep idx logEntry runsScored struckOut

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
renderLogEntryAt :: Int -> Int -> Int -> Log -> Int -> Bool -> Html
renderLogEntryAt gameNum activeStep idx logEntry runsScored struckOut =
  H.div
    ! A.class_ (stringValue entryClasses)
    ! dataAttr "step" (show idx)
    ! stepTo gameNum idx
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
