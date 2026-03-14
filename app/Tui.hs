{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Tui
  ( runTui,
  )
where

import Brick
  ( App (..),
    BrickEvent (..),
    EventM,
    Padding (..),
    Widget,
    attrMap,
    defaultMain,
    halt,
    hLimit,
    padAll,
    padLeft,
    str,
    strWrap,
    vBox,
    withAttr,
    (<+>),
    (<=>),
  )
import Brick.AttrMap (AttrMap, attrName)
import Brick.Focus (FocusRing, focusGetCurrent, focusNext, focusPrev, focusRing, focusRingCursor)
import Brick.Main (showFirstCursor)
import Brick.Util (fg)
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Center (center, hCenter)
import Brick.Widgets.List
  ( List,
    list,
    listMoveDown,
    listMoveToBeginning,
    listMoveToEnd,
    listMoveUp,
    listReplace,
    listSelectedElement,
    renderList,
  )
import Control.Exception (SomeException, try)
import Control.Lens.TH (makeLenses)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (get, put)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import Graphics.Vty (Event (..), Key (..), Modifier (..))
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))
import System.Info (os)
import System.IO (hClose, hFlush, hPutStr)
import System.Process (createProcess, proc, std_in, StdStream (CreatePipe), waitForProcess)

import File (generateEnvString)
import Vault (saveVault)
import Graphics.Vty.Attributes (bold, blue, cyan, defAttr, white, withStyle)

data Name
  = VarList
  | PasteEditor
  | RequiredList
  | MapList
  | VaultVarsList
  deriving (Eq, Ord, Show)

data TuiMode
  = MainView
  | AddKey
  | PasteRequired
  | MappingView
  deriving (Eq, Show)

data MappingEditMode
  = MappingNormal
  | MappingInsert
  deriving (Eq, Show)

data TuiState = TuiState
  { _vaultPath :: FilePath,
    _vaultVars :: [(String, String)],
    _mode :: TuiMode,
    _varList :: List Name (String, String),
    _pasteBuffer :: String,
    _requiredNames :: [String],
    _requiredList :: List Name String,
    _mapping :: M.Map String String,
    _mapList :: List Name (String, String),
    _vaultVarsList :: List Name String,
    _mappingFocusRing :: FocusRing Name,
    _mappingEditMode :: MappingEditMode,
    _mappingInput :: String,
    _message :: String
  }
  deriving (Show)

makeLenses 'TuiState

mkTuiState :: FilePath -> [(String, String)] -> TuiState
mkTuiState vaultPath vars =
  let v = V.fromList vars
      vl = list VarList v 1
      pasteBuf = ""
      rl = list RequiredList (V.fromList []) 1
      ml = list MapList (V.fromList []) 1
      vvl = list VaultVarsList (V.fromList $ map fst vars) 1
      mfr = focusRing [MapList, VaultVarsList]
   in TuiState
        { _vaultPath = vaultPath,
          _vaultVars = vars,
          _mode = MainView,
          _varList = vl,
          _pasteBuffer = pasteBuf,
          _requiredNames = [],
          _requiredList = rl,
          _mapping = M.empty,
          _mapList = ml,
          _vaultVarsList = vvl,
          _mappingFocusRing = mfr,
          _mappingEditMode = MappingNormal,
          _mappingInput = "",
          _message = mainViewMessage
        }

mainViewMessage :: String
mainViewMessage = "j/k: down/up  gg/G: top/end  a: add  d: delete  w: save  n: paste  q: quit"

mappingViewMessage :: MappingEditMode -> String
mappingViewMessage MappingNormal =
  "NORMAL  h/l or ←/→: switch column  j/k: move  d: clear mapping  i/a: insert  Enter: set  g/w: copy to clipboard  Esc: back"
mappingViewMessage MappingInsert =
  "INSERT  type to edit  Enter: confirm  Esc: normal mode"

copyToClipboard :: String -> IO (Either String ())
copyToClipboard text = do
  let (cmd, args) =
        if os == "darwin"
          then ("pbcopy", [])
          else ("xclip", ["-selection", "clipboard"])
  result <-
    try
      ( do
          (Just inh, _, _, ph) <- createProcess (proc cmd args) { std_in = CreatePipe }
          hPutStr inh text
          hFlush inh
          hClose inh
          _ <- waitForProcess ph
          return ()
      ) ::
      IO (Either SomeException ())
  case result of
    Left _ ->
      return (Left ("Clipboard failed: " ++ cmd ++ " not available?"))
    Right () -> return (Right ())

drawUI :: TuiState -> [Widget Name]
drawUI s =
  [ center $
      vBox
        [ hCenter $ str " envault ",
          hCenter $ str " encrypted env vars ",
          padTop 1 $ drawMode s,
          padTop 1 $
          withAttr (attrName "help") $
            strWrap
              (if _mode s == MappingView
                 then mappingViewMessage (_mappingEditMode s)
                 else _message s)
        ]
  ]

drawMode :: TuiState -> Widget Name
drawMode s =
  case _mode s of
    MainView -> drawMainView s
    AddKey -> drawAddKeyView s
    PasteRequired -> drawPasteView s
    MappingView -> drawMappingView s

drawMainView :: TuiState -> Widget Name
drawMainView s =
  borderWithLabel (str " Vault variables ") $
    vBox
      [ str " Name "
          <+> padLeft Max (str " Value "),
        hBorder,
        renderList listDrawVar True (_varList s)
      ]
  where
    listDrawVar _ (name, val) =
      str name <+> padLeft Max (str (mask val))
    mask v
      | null v = ""
      | otherwise = take 8 v ++ "***"

inputBoxWidth :: Int
inputBoxWidth = 200

drawAddKeyView :: TuiState -> Widget Name
drawAddKeyView s =
  hLimit inputBoxWidth $
    borderWithLabel (str " Add key (first line = name, rest = value) ") $
      padAll 1 $
        strWrap (_pasteBuffer s ++ "_")

drawPasteView :: TuiState -> Widget Name
drawPasteView s =
  hLimit inputBoxWidth $
    borderWithLabel (str " Paste required env var names (one per line) ") $
      padAll 1 $
        strWrap (_pasteBuffer s ++ "_")

drawMappingView :: TuiState -> Widget Name
drawMappingView s =
  let leftFocused = focusGetCurrent (_mappingFocusRing s) == Just MapList
      rightFocused = focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList
      leftPanel =
        (if leftFocused then withAttr (attrName "listSelected") else id) $
          borderWithLabel (str " Required | Mapped to ") $
            vBox
              [ str " Required "
                  <+> padLeft Max (str " Mapped to "),
                hBorder,
                renderList (listDrawMap s) leftFocused (_mapList s)
              ]
      rightPanel =
        (if rightFocused then withAttr (attrName "listSelected") else id) $
          borderWithLabel (str " Saved env vars ") $
            renderList listDrawVault rightFocused (_vaultVarsList s)
   in leftPanel <+> padLeft Max (str " ") <+> rightPanel
  where
    listDrawMap st selected (req, chosen) =
      let rowContent = str req <+> padLeft Max (str (if selected then _mappingInput st else chosen))
       in if selected then withAttr (attrName "listSelectedBold") rowContent else rowContent
    listDrawVault selected vname =
      let rowContent = str vname
       in if selected then withAttr (attrName "listSelectedBold") rowContent else rowContent

padTop n w = (vBox $ replicate n (str "")) <=> w

handleEvent :: BrickEvent Name () -> EventM Name TuiState ()
handleEvent (VtyEvent e) = do
  s <- get
  case _mode s of
    MainView -> handleMainEvent s e
    AddKey -> handleAddKeyEvent s e
    PasteRequired -> handlePasteEvent s e
    MappingView -> handleMappingEvent s e
handleEvent _ = return ()

handleMainEvent :: TuiState -> Event -> EventM Name TuiState ()
handleMainEvent s (EvKey KEsc _) = halt
handleMainEvent s (EvKey (KChar 'q') _) = halt
handleMainEvent s (EvKey (KChar 'w') _) = do
  res <- liftIO $ saveVault (_vaultPath s) (_vaultVars s)
  case res of
    Left err -> put (s {_message = "Save failed: " ++ err})
    Right () -> put (s {_message = "Saved. " ++ mainViewMessage})
handleMainEvent s (EvKey (KChar 'a') _) =
  put
    s
      { _mode = AddKey,
        _pasteBuffer = "",
        _message = "Line 1 = key name, line 2 = value. Enter again to save. Esc to cancel"
      }
handleMainEvent s (EvKey (KChar 'n') _) =
  put
    s
      { _mode = PasteRequired,
        _pasteBuffer = "",
        _message = "Paste var names (one per line). Enter again to confirm. Esc to cancel"
      }
handleMainEvent s (EvKey (KChar 'd') _) =
  case listSelectedElement (_varList s) of
    Nothing -> return ()
    Just (idx, (name, _)) -> do
      let newVars = [p | p <- _vaultVars s, fst p /= name]
      res <- liftIO $ saveVault (_vaultPath s) newVars
      case res of
        Left err -> put (s {_message = "Delete failed: " ++ err})
        Right () -> do
          let sel = if null newVars then Nothing else Just (min idx (length newVars - 1))
          let vl = listReplace (V.fromList newVars) sel (_varList s)
          put (s {_vaultVars = newVars, _varList = vl, _message = "Deleted. " ++ mainViewMessage})
handleMainEvent s (EvKey (KChar 'j') _) = put (s {_varList = listMoveDown (_varList s)})
handleMainEvent s (EvKey (KChar 'k') _) = put (s {_varList = listMoveUp (_varList s)})
handleMainEvent s (EvKey (KChar 'g') mods)
  | MShift `elem` mods = put (s {_varList = listMoveToEnd (_varList s)})
  | otherwise = put (s {_varList = listMoveToBeginning (_varList s)})
handleMainEvent s (EvKey KUp _) = put (s {_varList = listMoveUp (_varList s)})
handleMainEvent s (EvKey KDown _) = put (s {_varList = listMoveDown (_varList s)})
handleMainEvent s (EvKey KHome _) = put (s {_varList = listMoveToBeginning (_varList s)})
handleMainEvent s (EvKey KEnd _) = put (s {_varList = listMoveToEnd (_varList s)})
handleMainEvent s _ = return ()

isConfirmKey :: Event -> Bool
isConfirmKey (EvKey KEnter mods) = MCtrl `elem` mods
isConfirmKey (EvKey (KChar 'j') mods) = MCtrl `elem` mods
isConfirmKey (EvKey (KChar 'w') mods) = MCtrl `elem` mods
isConfirmKey (EvKey (KChar c) mods) = MCtrl `elem` mods && (c == '\n' || c == '\r')
isConfirmKey _ = False

addKeySave :: TuiState -> EventM Name TuiState ()
addKeySave s = do
  let buf = _pasteBuffer s
  let lines' = Prelude.lines buf
  case lines' of
    (nameLine : valueLines) -> do
      let name = trim nameLine
      let value = Prelude.unlines valueLines
      if null name
        then put (s {_message = "Key name cannot be empty"})
        else do
          res <- liftIO $ saveVault (_vaultPath s) ((name, value) : _vaultVars s)
          case res of
            Left err -> put (s {_message = "Save failed: " ++ err})
            Right () -> do
              let newVars = (name, value) : _vaultVars s
              let vl = listReplace (V.fromList newVars) (Just 0) (_varList s)
              put
                s
                  { _mode = MainView,
                    _vaultVars = newVars,
                    _varList = vl,
                    _pasteBuffer = "",
                    _message = "Saved. " ++ mainViewMessage
                  }
    _ ->
      put (s {_message = "Key name on first line, value on second line"})
  where
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

handleAddKeyEvent :: TuiState -> Event -> EventM Name TuiState ()
handleAddKeyEvent s (EvKey KEsc _) = put (s {_mode = MainView, _pasteBuffer = "", _message = mainViewMessage})
handleAddKeyEvent s (EvKey (KChar '[') mods) | MCtrl `elem` mods =
  put (s {_mode = MainView, _pasteBuffer = "", _message = mainViewMessage})
handleAddKeyEvent s e | isConfirmKey e = addKeySave s
handleAddKeyEvent s (EvKey KEnter _) =
  if '\n' `elem` _pasteBuffer s
    then addKeySave s
    else put (s {_pasteBuffer = _pasteBuffer s ++ "\n"})
handleAddKeyEvent s (EvKey (KChar c) _) = put (s {_pasteBuffer = _pasteBuffer s ++ [c]})
handleAddKeyEvent s (EvKey KBS _) =
  put (s {_pasteBuffer = initSafe (_pasteBuffer s)})
  where
    initSafe [] = []
    initSafe xs = init xs
handleAddKeyEvent s _ = return ()

pasteConfirm :: TuiState -> EventM Name TuiState ()
pasteConfirm s' = do
  let lineList = Prelude.lines (_pasteBuffer s')
  let required = L.nub . filter (not . null) $ lineList
  let rl = listReplace (V.fromList required) (Just 0) (_requiredList s')
  let pairs = [(r, fromMaybe "" (M.lookup r (_mapping s'))) | r <- required]
  let ml = listReplace (V.fromList pairs) (Just 0) (_mapList s')
  let vvl = listReplace (V.fromList $ map fst (_vaultVars s')) (Just 0) (_vaultVarsList s')
  let firstChosen = fromMaybe "" (listToMaybe required >>= \r -> M.lookup r (_mapping s'))
  put
    s'
      { _mode = MappingView,
        _requiredNames = required,
        _requiredList = rl,
        _mapList = ml,
        _vaultVarsList = vvl,
        _mappingFocusRing = focusRing [MapList, VaultVarsList],
        _mappingEditMode = MappingNormal,
        _mappingInput = firstChosen,
        _pasteBuffer = "",
        _message = mappingViewMessage MappingNormal
      }

handlePasteEvent :: TuiState -> Event -> EventM Name TuiState ()
handlePasteEvent s (EvKey KEsc _) = put (s {_mode = MainView, _message = mainViewMessage})
handlePasteEvent s (EvKey (KChar '[') mods) | MCtrl `elem` mods =
  put (s {_mode = MainView, _message = mainViewMessage})
handlePasteEvent s e | isConfirmKey e = pasteConfirm s
handlePasteEvent s (EvKey KEnter _) =
  if '\n' `elem` _pasteBuffer s then pasteConfirm s else put (s {_pasteBuffer = _pasteBuffer s ++ "\n"})
handlePasteEvent s (EvKey (KChar c) _) = put (s {_pasteBuffer = _pasteBuffer s ++ [c]})
handlePasteEvent s (EvKey KBS _) =
  put (s {_pasteBuffer = initSafe (_pasteBuffer s)})
  where
    initSafe [] = []
    initSafe xs = init xs
handlePasteEvent _s _ = return ()

commitCurrentRow :: TuiState -> TuiState
commitCurrentRow s =
  case listSelectedElement (_mapList s) of
    Nothing -> s
    Just (idx, (req, _)) ->
      let mapping' = M.insert req (_mappingInput s) (_mapping s)
          newPairs = [(r, fromMaybe "" (M.lookup r mapping')) | r <- _requiredNames s]
          ml' = listReplace (V.fromList newPairs) (Just idx) (_mapList s)
       in s {_mapping = mapping', _mapList = ml'}

fallbackEnvContent :: [String] -> M.Map String String -> [(String, String)] -> String
fallbackEnvContent required mapping vaultVars =
  unlines
    [ req ++ "=" ++ fromMaybe "" (M.lookup req mapping >>= \vaultName -> lookup vaultName vaultVars)
    | req <- required
    ]

copyEnvToClipboard :: TuiState -> EventM Name TuiState ()
copyEnvToClipboard s = do
  cwd <- liftIO getCurrentDirectory
  result <- liftIO $ generateEnvString (cwd </> ".env.example") (_mapping s) (_vaultVars s)
  let content = case result of
        Right c -> c
        Left _ -> fallbackEnvContent (_requiredNames s) (_mapping s) (_vaultVars s)
  if null content
    then put (s {_message = case result of Left err -> err; Right _ -> "Nothing to copy"})
    else do
      copyResult <- liftIO $ copyToClipboard content
      case copyResult of
        Left copyErr -> put (s {_message = copyErr})
        Right () -> put (s {_message = "Copied to clipboard. " ++ mappingViewMessage MappingNormal})

handleMappingEvent :: TuiState -> Event -> EventM Name TuiState ()
handleMappingEvent s e
  | _mappingEditMode s == MappingInsert = handleMappingInsert s e
  | otherwise = handleMappingNormal s e

handleMappingInsert :: TuiState -> Event -> EventM Name TuiState ()
handleMappingInsert s (EvKey KEsc _) =
  put (s {_mappingEditMode = MappingNormal, _message = mappingViewMessage MappingNormal})
handleMappingInsert s (EvKey (KChar '[') mods) | MCtrl `elem` mods =
  put (s {_mappingEditMode = MappingNormal, _message = mappingViewMessage MappingNormal})
handleMappingInsert s (EvKey (KChar c) _) = put (s {_mappingInput = _mappingInput s ++ [c]})
handleMappingInsert s (EvKey KBS _) =
  put (s {_mappingInput = backspace (_mappingInput s)})
  where
    backspace [] = []
    backspace xs = init xs
handleMappingInsert s (EvKey KEnter _) = do
  let s' = commitCurrentRow s
  put (s' {_mappingEditMode = MappingNormal, _message = mappingViewMessage MappingNormal})
handleMappingInsert s _ = return ()

handleMappingNormal :: TuiState -> Event -> EventM Name TuiState ()
handleMappingNormal s (EvKey KEsc _) =
  put (s {_mode = MainView, _message = mainViewMessage})
handleMappingNormal s (EvKey (KChar '[') mods) | MCtrl `elem` mods =
  put (s {_mode = MainView, _message = mainViewMessage})
handleMappingNormal s (EvKey (KChar 'd') _)
  | focusGetCurrent (_mappingFocusRing s) == Just MapList =
      case listSelectedElement (_mapList s) of
        Just (idx, (req, _)) -> do
          let mapping' = M.insert req "" (_mapping s)
          let newPairs = [(r, fromMaybe "" (M.lookup r mapping')) | r <- _requiredNames s]
          let ml = listReplace (V.fromList newPairs) (Just idx) (_mapList s)
          put (s {_mapping = mapping', _mapList = ml, _mappingInput = ""})
        Nothing -> return ()
  | otherwise = return ()
handleMappingNormal s (EvKey (KChar 'i') mods) | MCtrl `elem` mods =
  put (s {_mappingFocusRing = focusNext (_mappingFocusRing s)})
handleMappingNormal s (EvKey (KChar 'i') _) =
  put (s {_mappingEditMode = MappingInsert, _message = mappingViewMessage MappingInsert})
handleMappingNormal s (EvKey (KChar 'a') _) =
  put (s {_mappingEditMode = MappingInsert, _message = mappingViewMessage MappingInsert})
handleMappingNormal s (EvKey (KChar '\t') mods) | MShift `elem` mods =
  put (s {_mappingFocusRing = focusPrev (_mappingFocusRing s)})
handleMappingNormal s (EvKey (KChar '\t') _) =
  put (s {_mappingFocusRing = focusNext (_mappingFocusRing s)})
handleMappingNormal s (EvKey KBackTab _) =
  put (s {_mappingFocusRing = focusPrev (_mappingFocusRing s)})
handleMappingNormal s (EvKey KRight mods) | MCtrl `elem` mods =
  put (s {_mappingFocusRing = focusNext (_mappingFocusRing s)})
handleMappingNormal s (EvKey KLeft mods) | MCtrl `elem` mods =
  put (s {_mappingFocusRing = focusPrev (_mappingFocusRing s)})
handleMappingNormal s (EvKey KRight _)
  | focusGetCurrent (_mappingFocusRing s) == Just MapList =
      put (s {_mappingFocusRing = focusNext (_mappingFocusRing s)})
  | otherwise = return ()
handleMappingNormal s (EvKey KLeft _)
  | focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList =
      put (s {_mappingFocusRing = focusPrev (_mappingFocusRing s)})
  | otherwise = return ()
handleMappingNormal s (EvKey (KChar 'h') _)
  | focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList =
      put (s {_mappingFocusRing = focusPrev (_mappingFocusRing s)})
  | otherwise = return ()
handleMappingNormal s (EvKey (KChar 'l') _)
  | focusGetCurrent (_mappingFocusRing s) == Just MapList =
      put (s {_mappingFocusRing = focusNext (_mappingFocusRing s)})
  | otherwise = return ()
handleMappingNormal s (EvKey KEnter _)
  | focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList =
      case (listSelectedElement (_mapList s), listSelectedElement (_vaultVarsList s)) of
        (Just (idx, (req, _)), Just (_, vaultName)) -> do
          let mapping' = M.insert req vaultName (_mapping s)
          let newPairs = [(r, fromMaybe "" (M.lookup r mapping')) | r <- _requiredNames s]
          let ml = listReplace (V.fromList newPairs) (Just idx) (_mapList s)
          put (s {_mapping = mapping', _mapList = ml, _mappingInput = vaultName})
        _ -> return ()
  | otherwise = put (commitCurrentRow s)
handleMappingNormal s (EvKey (KChar 'g') mods) | MShift `elem` mods =
  if focusGetCurrent (_mappingFocusRing s) == Just MapList
    then do
      let s1 = commitCurrentRow s
      let s2 = s1 {_mapList = listMoveToEnd (_mapList s1)}
      let s3 = case listSelectedElement (_mapList s2) of
            Just (_, (_, chosen)) -> s2 {_mappingInput = chosen}
            Nothing -> s2
      put s3
    else put (s {_vaultVarsList = listMoveToEnd (_vaultVarsList s)})
handleMappingNormal s (EvKey (KChar 'g') _) = copyEnvToClipboard s
handleMappingNormal s (EvKey (KChar 'w') _) = copyEnvToClipboard s
handleMappingNormal s (EvKey KUp _) =
  if focusGetCurrent (_mappingFocusRing s) == Just MapList
    then do
      let s1 = commitCurrentRow s
      let s2 = s1 {_mapList = listMoveUp (_mapList s1)}
      let s3 = case listSelectedElement (_mapList s2) of
            Just (_, (_, chosen)) -> s2 {_mappingInput = chosen}
            Nothing -> s2
      put s3
    else put (s {_vaultVarsList = listMoveUp (_vaultVarsList s)})
handleMappingNormal s (EvKey KDown _) =
  if focusGetCurrent (_mappingFocusRing s) == Just MapList
    then do
      let s1 = commitCurrentRow s
      let s2 = s1 {_mapList = listMoveDown (_mapList s1)}
      let s3 = case listSelectedElement (_mapList s2) of
            Just (_, (_, chosen)) -> s2 {_mappingInput = chosen}
            Nothing -> s2
      put s3
    else put (s {_vaultVarsList = listMoveDown (_vaultVarsList s)})
handleMappingNormal s (EvKey (KChar 'j') _) =
  if focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList
    then put (s {_vaultVarsList = listMoveDown (_vaultVarsList s)})
    else do
      let s1 = commitCurrentRow s
      let s2 = s1 {_mapList = listMoveDown (_mapList s1)}
      let s3 = case listSelectedElement (_mapList s2) of
            Just (_, (_, chosen)) -> s2 {_mappingInput = chosen}
            Nothing -> s2
      put s3
handleMappingNormal s (EvKey (KChar 'k') _) =
  if focusGetCurrent (_mappingFocusRing s) == Just VaultVarsList
    then put (s {_vaultVarsList = listMoveUp (_vaultVarsList s)})
    else do
      let s1 = commitCurrentRow s
      let s2 = s1 {_mapList = listMoveUp (_mapList s1)}
      let s3 = case listSelectedElement (_mapList s2) of
            Just (_, (_, chosen)) -> s2 {_mappingInput = chosen}
            Nothing -> s2
      put s3
handleMappingNormal s (EvKey KHome _) =
  if focusGetCurrent (_mappingFocusRing s) == Just MapList
    then put (s {_mapList = listMoveToBeginning (_mapList s)})
    else put (s {_vaultVarsList = listMoveToBeginning (_vaultVarsList s)})
handleMappingNormal s (EvKey KEnd _) =
  if focusGetCurrent (_mappingFocusRing s) == Just MapList
    then put (s {_mapList = listMoveToEnd (_mapList s)})
    else put (s {_vaultVarsList = listMoveToEnd (_vaultVarsList s)})
handleMappingNormal s _ = return ()

attrMapFn :: TuiState -> AttrMap
attrMapFn _ =
  attrMap
    defAttr
    [ (attrName "listSelected", fg blue),
      (attrName "listSelectedBold", fg blue `withStyle` bold),
      (attrName "help", fg cyan),
      (attrName "border", fg white)
    ]

app :: App TuiState () Name
app =
  App
    { appDraw = drawUI,
      appChooseCursor = \s locs ->
        if _mode s == MappingView
          then focusRingCursor _mappingFocusRing s locs
          else showFirstCursor s locs,
      appHandleEvent = handleEvent,
      appStartEvent = pure (),
      appAttrMap = const $ attrMapFn undefined
    }

runTui :: FilePath -> [(String, String)] -> IO ()
runTui vaultPath vars = do
  _ <- defaultMain app (mkTuiState vaultPath vars)
  pure ()
