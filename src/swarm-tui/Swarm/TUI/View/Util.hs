{-# LANGUAGE OverloadedStrings #-}

-- |
-- SPDX-License-Identifier: BSD-3-Clause
module Swarm.TUI.View.Util where

import Brick hiding (Direction, Location)
import Brick.Focus (FocusRing, focusGetCurrent, focusRing)
import Brick.Keybindings (Binding (..), KeyConfig, firstActiveBinding, ppKey, ppModifier)
import Brick.Widgets.Dialog
import Brick.Widgets.List qualified as BL
import Control.Lens hiding (Const, from)
import Control.Monad.Reader (withReaderT)
import Control.Monad.State (State, evalState)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.List.Split (splitOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Vty qualified as V
import Swarm.Game.Cosmetic.Attribute (Attribute)
import Swarm.Game.Cosmetic.Color (AttributeMap, PreservableColor)
import Swarm.Game.Entity as E
import Swarm.Game.Land
import Swarm.Game.Scenario (scenarioMetadata, scenarioName)
import Swarm.Game.Scenario.Status
import Swarm.Game.ScenarioInfo (scenarioItemName)
import Swarm.Game.State
import Swarm.Game.State.Landscape
import Swarm.Game.State.Substate
import Swarm.Game.Terrain
import Swarm.Language.Syntax (Anchor, ImportPhaseFor, Syntax, Unresolvable)
import Swarm.Language.Types (Polytype)
import Swarm.Pretty (PrettyPrec, prettyTextLine)
import Swarm.TUI.Model
import Swarm.TUI.Model.Event (SwarmEvent)
import Swarm.TUI.Model.Menu
import Swarm.TUI.Model.UI.Gameplay
import Swarm.TUI.View.Attribute.Attr
import Swarm.TUI.View.CellDisplay
import Swarm.Text.Markdown qualified as Markdown
import Swarm.Util (maximum0)
import Witch (from, into)

data ScenarioSeriesContext = ScenarioSeriesContext
  { scenarioSeries :: [ScenarioWith ScenarioPath]
  , currentMenuName :: Maybe Text
  , hasMenu :: Bool
  }

generateScenarioEndModal ::
  ScenarioSeriesContext ->
  EndScenarioModalType ->
  ScenarioState ->
  Modal
generateScenarioEndModal (ScenarioSeriesContext scenarioList scenarioMenuName isNoMenu) mt s =
  Modal (EndScenarioModal mt) $
    dialog (Just $ str title) buttons (maxModalWindowWidth `min` requiredWidth)
 where
  currentScenario = s ^. uiGameplay . scenarioRef
  currentSeed = s ^. gameState . randomness . seed

  (title, buttons, requiredWidth) = case mt of
    ScenarioFinishModal WinModal -> mkWinModal
    ScenarioFinishModal LoseModal -> mkLoseModal
    QuitModal -> mkQuitModal
    KeepPlayingModal -> ("", Just (Button CancelButton, [("OK", Button CancelButton, Cancel)]), 80)

  mkWinModal =
    ( ""
    , Just
        ( Button NextButton
        , [ (nextMsg, Button NextButton, Next remainingScenarios)
          | Just remainingScenarios <- [NE.nonEmpty scenarioList]
          ]
            ++ [ (stopMsg, Button QuitButton, QuitAction)
               , (continueMsg, Button KeepPlayingButton, KeepPlaying)
               ]
        )
    , sum (map length [nextMsg, stopMsg, continueMsg]) + 32
    )
   where
    nextMsg = "Next challenge!"

  maybeStartOver = do
    cs <- currentScenario
    return ("Start over", Button StartOverButton, StartOver currentSeed cs)

  mkLoseModal =
    ( ""
    , Just
        ( Button $ if isJust currentScenario then StartOverButton else QuitButton
        , catMaybes
            [ Just (stopMsg, Button QuitButton, QuitAction)
            , maybeStartOver
            , Just (continueMsg, Button KeepPlayingButton, KeepPlaying)
            ]
        )
    , sum (map length [stopMsg, continueMsg]) + 32
    )

  stopMsg = fromMaybe ("Quit to" ++ maybe "" (" " ++) (into @String <$> scenarioMenuName) ++ " menu") haltingMessage
  continueMsg = "Keep playing"

  haltingMessage =
    if isNoMenu
      then Just "Quit"
      else Nothing

  mkQuitModal =
    ( ""
    , Just
        ( Button CancelButton
        , catMaybes
            [ Just ("Keep playing", Button CancelButton, Cancel)
            , maybeStartOver
            , Just (stopMsg, Button QuitButton, QuitAction)
            ]
        )
    , T.length (quitMsg isNoMenu) + 4
    )

-- | Generate a fresh modal window of the requested type.
generateModal :: ScenarioState -> MidScenarioModalType -> Modal
generateModal s mt =
  Modal (MidScenarioModal mt) $
    dialog (Just $ str title) buttons (maxModalWindowWidth `min` requiredWidth)
 where
  currentScenario = s ^. uiGameplay . scenarioRef

  configWidth = 160
  descriptionWidth = 100
  (title, buttons, requiredWidth) =
    case mt of
      ConfigModal -> (" Configuration ", Nothing, configWidth)
      RobotsModal -> ("Robots", Nothing, descriptionWidth)
      RecipesModal -> ("Available Recipes", Nothing, descriptionWidth)
      CommandsModal -> ("Available Commands", Nothing, descriptionWidth)
      MessagesModal -> ("Messages", Nothing, descriptionWidth)
      StructuresModal -> ("Buildable Structures", Nothing, descriptionWidth)
      DescriptionModal e -> (descriptionTitle e, Nothing, descriptionWidth)
      GoalModal ->
        let goalModalTitle = case currentScenario of
              Nothing -> "Goal"
              Just (ScenarioWith scenario _) -> scenario ^. scenarioMetadata . scenarioName
         in (" " <> T.unpack goalModalTitle <> " ", Nothing, descriptionWidth)
      TerrainPaletteModal -> ("Terrain", Nothing, w)
       where
        tm = s ^. gameState . landscape . terrainAndEntities . terrainMap
        wordLength = maximum0 $ map (T.length . getTerrainWord) (M.keys $ terrainByName tm)
        w = wordLength + 6
      EntityPaletteModal -> ("Entity", Nothing, 30)

-- | Render the type of the current REPL input to be shown to the user.
drawType :: Polytype -> Widget Name
drawType ty = Widget Fixed Fixed $ do
  ctx <- getContext
  let w = ctx ^. availWidthL
      renderedTy = prettyTextLine ty
      displayedTy
        | T.length renderedTy <= w `div` 2 - 2 = renderedTy
        | otherwise = T.take (w `div` 2 - 2 - 3) renderedTy <> "..."
  render . withAttr infoAttr . padLeftRight 1 . txt $ displayedTy

-- | Draw a markdown document with simple code, bold, or italic attributes.
drawMarkdown ::
  (PrettyPrec (Anchor (ImportPhaseFor phase)), Unresolvable (ImportPhaseFor phase)) =>
  Markdown.Document (Syntax phase) -> Widget Name
drawMarkdown = drawMarkdownWithLinks (focusRing [])

-- | Draw a markdown document with simple code, bold, or italic
--   attributes.  Also highlight the currently focused link using the
--   provided focus ring.
--
-- TODO: #574 Code blocks should probably be handled separately.
drawMarkdownWithLinks ::
  (PrettyPrec (Anchor (ImportPhaseFor phase)), Unresolvable (ImportPhaseFor phase)) =>
  FocusRing Name -> Markdown.Document (Syntax phase) -> Widget Name
drawMarkdownWithLinks linkFocusRing d = do
  Widget Greedy Fixed $ do
    ctx <- getContext
    let w = ctx ^. availWidthL

    -- Compile + layout the parsed Markdown document into a token stream
    let docStream :: [Markdown.OutputToken] = Markdown.documentToStream (Just w) d

    -- Split the stream at paragraph breaks, render each paragraph,
    -- and lay them out with spacing
    render . layoutParagraphs . map renderPara . splitOn [Markdown.Para] $ docStream
 where
  focusedLink :: Maybe Name
  focusedLink = focusGetCurrent linkFocusRing

  -- To render a paragraph, split on newlines and then render each
  -- line while keeping track of an attribute stack.
  renderPara :: [Markdown.OutputToken] -> Widget Name
  renderPara =
    flip evalState []
      . fmap vBox
      . mapM (fmap (renderLine . catMaybes) . mapM renderToken)
      . splitOn [Markdown.Newline]

  -- Like hBox, except produce a widget that takes one line of
  -- vertical space in the case of an empty list
  renderLine :: [Widget Name] -> Widget Name
  renderLine [] = txt " "
  renderLine ws = hBox ws

  renderToken :: Markdown.OutputToken -> State [Markdown.TxtAttr] (Maybe (Widget Name))
  renderToken = \case
    Markdown.TextToken t -> Just <$> applyAttrs (txt t)
    Markdown.PushAttr a -> Nothing <$ modify (a :)
    Markdown.PopAttr -> Nothing <$ modify (drop 1)
    -- These last two cases shouldn't happen, since we split on Para and
    -- Newline.  Output something that will make it obvious if we ever
    -- violate that invariant.
    Markdown.Newline -> pure . Just $ txt "[[NEWLINE]]"
    Markdown.Para -> pure . Just $ txt "[[PARA]]"

  applyAttrs :: Widget Name -> State [Markdown.TxtAttr] (Widget Name)
  applyAttrs w = foldr applyAttr w <$> get

  applyAttr :: Markdown.TxtAttr -> Widget Name -> Widget Name
  applyAttr = \case
    Markdown.Strong -> withAttr boldAttr
    Markdown.Emphasis -> withAttr italicAttr
    Markdown.Raw f -> withAttr (rawAttr f)
    Markdown.Code -> withAttr highlightAttr
    Markdown.Link dest _title -> clickable (UILink dest) . highlightLink (UILink dest)

  highlightLink dest
    | focusedLink == Just dest = withAttr focusHighlightAttr
    | otherwise = withAttr highlightAttr

  rawAttr = \case
    "entity" -> greenAttr
    "structure" -> redAttr
    "tag" -> yellowAttr
    "robot" -> beigeAttr
    "type" -> magentaAttr
    _snippet -> highlightAttr -- same as plain code

drawLabeledTerrainSwatch :: Map Attribute PreservableColor -> TerrainMap -> TerrainType -> Widget Name
drawLabeledTerrainSwatch aMap tm a =
  tile <+> str materialName
 where
  tile =
    padRight (Pad 1)
      . texelWidget
      . maybe mempty (terrainTexel aMap)
      $ M.lookup a (terrainByName tm)

  materialName = init $ show a

descriptionTitle :: Entity -> String
descriptionTitle e = " " ++ from @Text (e ^. entityName) ++ " "

-- | Width cap for modal and error message windows
maxModalWindowWidth :: Int
maxModalWindowWidth = 500

-- | Get the name of the current New Game menu.
curMenuName :: Menu -> Maybe Text
curMenuName m = case m of
  PlayMenu (_ :| (parentMenu : _)) ->
    Just (parentMenu ^. BL.listSelectedElementL . to scenarioItemName)
  PlayMenu _ -> Just "Scenarios"
  _ -> Nothing

quitMsg :: Bool -> Text
quitMsg isNoMenu =
  T.unwords
    [ "Are you sure you want to"
    , quitAction <> "?"
    , "All progress on this scenario will be lost!"
    ]
 where
  quitAction =
    if isNoMenu
      then "quit"
      else "return to the menu"

-- | Display a list of text-wrapped paragraphs with one blank line after each.
displayParagraphs :: [Text] -> Widget Name
displayParagraphs = layoutParagraphs . map txtWrap

-- | Display a list of paragraphs with one blank line after each but the last.
--
-- For the common case of `[Text]` use 'displayParagraphs'.
layoutParagraphs :: [Widget Name] -> Widget Name
layoutParagraphs ps = case unsnoc ps of
  Nothing -> emptyWidget
  Just (ps', p) -> vBox $ snoc (padBottom (Pad 1) <$> ps') p

data EllipsisSide = Beginning | End

withEllipsis :: EllipsisSide -> Text -> Widget Name
withEllipsis side t =
  Widget Greedy Fixed $ do
    ctx <- getContext
    let w = ctx ^. availWidthL
        ellipsis = T.replicate 3 $ T.singleton '.'
        tLength = T.length t
        newText =
          if tLength > w
            then case side of
              Beginning -> ellipsis <> T.drop (w - T.length ellipsis) t
              End -> T.take (w - T.length ellipsis) t <> ellipsis
            else t
    render $ txt newText

-- | Make a widget scrolling if it is bigger than the available
--   vertical space.  Thanks to jtdaugherty for this code.
maybeScroll :: (Ord n, Show n) => n -> Widget n -> Widget n
maybeScroll vpName contents =
  Widget Greedy Greedy $ do
    ctx <- getContext
    result <- withReaderT (availHeightL .~ 10000) (render contents)
    if V.imageHeight (result ^. imageL) <= ctx ^. availHeightL
      then return result
      else
        render
          . withVScrollBars OnRight
          . viewport vpName Vertical
          . Widget Fixed Fixed
          $ return result

-- | Draw the name of an entity, labelled with its visual
--   representation as a cell in the world.
drawLabelledEntityName :: AttributeMap -> Entity -> Widget n
drawLabelledEntityName aMap e =
  hBox
    [ padRight (Pad 2) (texelWidget (E.renderEntity aMap (const False) True e))
    , txt (e ^. entityName)
    ]

-- | Render the keybinding bound to a specific event.
bindingText :: KeyConfig SwarmEvent -> SwarmEvent -> Text
bindingText keyConf e = case b of
  Nothing -> ""
  Just (Binding k mods) -> T.intercalate "-" $ (ppModifier <$> toList mods) <> [ppKeyShort k]
 where
  b = firstActiveBinding keyConf e
  ppKeyShort = \case
    V.KUp -> "↑"
    V.KDown -> "↓"
    V.KLeft -> "←"
    V.KRight -> "→"
    key -> ppKey key
