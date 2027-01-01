{-# OPTIONS_GHC -Wno-missing-signatures #-}

import AConfig (AConfig (..), HstNm (HstNm), getConfig, hstNmCond)
import Calculator (calculatorPrompt)
import Control.Monad (when)
import Data.Char (ord)
import Data.List (elemIndex, intercalate, nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Monoid (All (..))
import Data.Typeable (Typeable)
import Foreign.C.Types (CChar)
import ExtraKeyCodes
import FineResize (FineResize (..))
import GridSelects (gsActionRunner, gsClaudeGoto, gsWindowGoto)
import LayoutHook (myLayout)
import PassFork
import SpawnWorkspaceHook (shiftToSpawnerWorkspace)
import System.Exit
import Utils (alacrittyFloatingOpt, floatingTermClass)
import XMonad as XM
import XMonad.Actions.CopyWindow
import XMonad.Actions.CycleWS (nextWS, prevWS, toggleOrView)
import qualified XMonad.Actions.EasyMotion as EM
import XMonad.Actions.FloatKeys
import XMonad.Actions.Promote
import XMonad.Actions.WorkspaceNames
import qualified XMonad.Hooks.EwmhDesktops as EWMH
import XMonad.Hooks.FloatConfigureReq (fixSteamFlicker)
import XMonad.Hooks.ManageHelpers (doCenterFloat)
import qualified XMonad.Hooks.FloatNext as FN
import qualified XMonad.Hooks.ManageDocks as MD
import qualified XMonad.Hooks.Modal as MDL
import XMonad.Hooks.RefocusLast
import XMonad.Hooks.ServerMode (serverModeEventHookF)
import XMonad.Hooks.UrgencyHook
import XMonad.Hooks.WorkspaceHistory (workspaceHistoryHook)
import qualified XMonad.Layout.BoringWindows as BRNG
import XMonad.Layout.LayoutModifier
import XMonad.Layout.ResizableTile
import XMonad.Layout.SubLayouts
import XMonad.Prompt
import XMonad.Prompt.FuzzyMatch
import XMonad.Prompt.Man
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.NamedScratchpad (NamedScratchpad (..), customFloating, namedScratchpadAction, namedScratchpadManageHook)
import qualified XMonad.Util.Run as XUR

-- matches surfcamCmd's mpv --geometry (1920x1080 bottom-right) on the 5120x2160
-- display, so the refloat-after-fullscreen lands in the same spot.
surfcamRect :: W.RationalRect
surfcamRect = W.RationalRect 0.617 0.463 0.375 0.5

scratchpads :: [NamedScratchpad]
scratchpads =
  [ NS "spotify" "spotify" (className =? "Spotify") (customFloating $ W.RationalRect 0.5 0.01 0.5 0.98),
    NS "todo" namedVim (className =? "todo") (customFloating $ W.RationalRect (1 / 6) (1 / 2) (2 / 5) (1 / 3)),
    NS "kmag" "kmag" (className =? "kmag") (customFloating $ W.RationalRect 0.05 0.9 0.9 0.1),
    NS "mpv" "mpv" (className =? "mpv" <&&> fmap not (appName =? "surfcam")) (customFloating $ W.RationalRect 0.25 0.01 0.5 0.4),
    NS "authy" "authy" (className =? "Authy Desktop") (customFloating $ W.RationalRect 0.25 0.01 0.5 0.4),
    NS "surfcam" surfcamCmd (appName =? "surfcam") (customFloating surfcamRect),
    NS "help" "~/nixos-config/Xmoflake/xmonad/show-keybindings.sh" (className =? "XmonadHelp") (customFloating $ W.RationalRect 0.4 0.05 0.2 0.9)
  ]
  where
    namedVim = "namedTerminal.sh todo pter $HOME/obsidian/hans/todo.txt"
    -- fetches a fresh Mux token and plays the live surf cam in mpv (see
    -- home/scripts.nix). --x11-name=surfcam sets the WM_CLASS instance so this
    -- keeps matching (appName =? "surfcam"); className stays "mpv".
    -- --geometry pins the native 1080p size + position (bottom-right, 40px from
    -- the right / 80px from the bottom); without it mpv auto-resizes to the video
    -- resolution on stream start and gets shoved flush into the corner.
    -- --osd-msg1 shows a centered "Loading" overlay while the core is idle
    -- (initial buffer / mid-stream rebuffer); it clears once playback starts.
    surfcamCmd =
      "boresurf-cam -- --x11-name=surfcam --force-window=immediate --geometry=1920x1080-40-80 "
        ++ "--osd-msg1='${?core-idle==yes:Loading surf cam...}' --osd-align-x=center --osd-align-y=center"

-- After EWMH's fullscreen handler sinks the window on un-fullscreen,
-- re-float the surfcam scratchpad so it returns to its picture-in-picture rect
-- instead of getting tiled into the layout.
surfcamRefloatHook :: Event -> X All
surfcamRefloatHook ClientMessageEvent {ev_window = w, ev_message_type = mt, ev_data = _ : dats} = do
  wmstate <- getAtom "_NET_WM_STATE"
  fsAtom <- getAtom "_NET_WM_STATE_FULLSCREEN"
  when (mt == wmstate && fromIntegral fsAtom `elem` dats) $ do
    isSurfcam <- runQuery (appName =? "surfcam") w
    when isSurfcam $ do
      isFloating <- gets (M.member w . W.floating . windowset)
      when (not isFloating) $ windows (W.float w surfcamRect)
  return (All True)
surfcamRefloatHook _ = return (All True)

withSurfcamRefloat :: XConfig l -> XConfig l
withSurfcamRefloat c = c {handleEventHook = handleEventHook c <+> surfcamRefloatHook}

------------------------------------------------------------------------
-- Quickshell popup focus tracking
-- Close popups when focus moves FROM a Quickshell popup TO another window

newtype LastFocusedWindow = LastFocusedWindow (Maybe Window)
  deriving (Typeable)

instance ExtensionClass LastFocusedWindow where
  initialValue = LastFocusedWindow Nothing

------------------------------------------------------------------------
-- Workspace banks: mod+minus flips mod+[1-9,0] (and its shift/ctrl/alt
-- variants) between workspaces 1-9,0 and 11-20.

newtype WorkspaceBank = WorkspaceBank Int
  deriving (Typeable)

instance ExtensionClass WorkspaceBank where
  initialValue = WorkspaceBank 0

workspaceBanks :: [[WorkspaceId]]
workspaceBanks =
  [ map show [1 .. 9 :: Int] ++ ["0"],
    map show [11 .. 20 :: Int]
  ]

toggleWorkspaceBank :: X ()
toggleWorkspaceBank = do
  WorkspaceBank b <- XS.get
  XS.put $ WorkspaceBank ((b + 1) `mod` length workspaceBanks)
  publishModalMode

-- Run f on the key'th workspace (0-based) of the active bank.
withBankWorkspace :: Int -> (WorkspaceId -> X ()) -> X ()
withBankWorkspace key f = do
  WorkspaceBank b <- XS.get
  f (workspaceBanks !! b !! key)

isQuickshellPopup :: Window -> X Bool
isQuickshellPopup w = do
  name <- runQuery title w
  return (name == "quickshell")

hidePopupsOnFocusChange :: X ()
hidePopupsOnFocusChange = do
  currentFocus <- gets (W.peek . windowset)
  LastFocusedWindow lastFocus <- XS.get
  when (currentFocus /= lastFocus) $ do
    XS.put (LastFocusedWindow currentFocus)
    -- Only hide if PREVIOUS window was a Quickshell popup
    case lastFocus of
      Just prevWin -> do
        wasQuickshell <- isQuickshellPopup prevWin
        when wasQuickshell $
          spawn "qs ipc -c system-popups call popups hideAll"
      Nothing -> return ()

setRootCardinals :: String -> [Int] -> X ()
setRootCardinals propName values = withDisplay $ \dpy -> do
  atom <- getAtom propName
  cardinal <- getAtom "CARDINAL"
  root <- asks theRoot
  io $ changeProperty32 dpy root atom cardinal propModeReplace (map fromIntegral values)

workspaceToIndex :: WorkspaceId -> Maybe Int
workspaceToIndex wsTag = elemIndex wsTag workspaceNames

publishQuickshellWorkspaceState :: X ()
publishQuickshellWorkspaceState = withWindowSet $ \ws -> do
  let occupied =
        sort
          . nub
          $ mapMaybe
            (workspaceToIndex . W.tag)
            [w | w <- W.workspaces ws, W.tag w /= "NSP", W.stack w /= Nothing]
  setRootCardinals "_XMONAD_QUICKSHELL_OCCUPIED" occupied

  urgentWins <- readUrgents
  let urgent =
        sort
          . nub
          $ mapMaybe
            (\win -> W.findTag win ws >>= workspaceToIndex)
            urgentWins
  setRootCardinals "_XMONAD_QUICKSHELL_URGENT" urgent

-- Label shown in the bar's mode indicator (via _XMONAD_MODAL_MODE) while
-- FloatNext's "float all new" toggle (mod+shift+y) is active. Unlike the
-- XMonad.Hooks.Modal modes, this is a persistent background toggle rather than a
-- keyboard-capturing mode, so it is folded into the same property here instead of
-- being a real MDL.Mode (which would shadow the normal keymap while active). An
-- active modal mode takes precedence over this label.
autoFloatLabel :: String
autoFloatLabel = "AutoFloat"

publishModalMode :: X ()
publishModalMode = do
  mMode <- MDL.logMode
  floatAll <- FN.willFloatAllNew
  WorkspaceBank bank <- XS.get
  let background =
        [autoFloatLabel | floatAll]
          ++ ["Bank " ++ show (bank + 1) | bank /= 0]
      modeStr = case mMode of
        Just m | not (null m) -> m
        _ -> intercalate " | " background -- ASCII only: written byte-per-char below
  withDisplay $ \dpy -> do
    atom <- getAtom "_XMONAD_MODAL_MODE"
    utf8 <- getAtom "UTF8_STRING"
    root <- asks theRoot
    let bytes = map (fromIntegral . ord) modeStr :: [CChar]
    io $ changeProperty8 dpy root atom utf8 propModeReplace bytes

-- Prompt theme
myXPConfig :: AConfig -> XPConfig
myXPConfig cfg =
  def
    { font = cl_font cfg,
      bgColor = cl_bg cfg,
      fgColor = cl_fg cfg,
      bgHLight = cl_bg cfg,
      fgHLight = cl_accent cfg,
      borderColor = cl_accent cfg,
      promptBorderWidth = 1,
      height = fromIntegral $ cl_xpHeight cfg,
      position = Bottom,
      historySize = 100,
      historyFilter = deleteConsecutive,
      autoComplete = Nothing,
      completionKey = (0, xK_Tab),
      searchPredicate = fuzzyMatch,
      sorter = fuzzySort
    }

myCmds :: AConfig -> XConfig Layout -> [(String, X ())]
myCmds cfg conf =
  [ ("default-layout", setLayout $ XM.layoutHook conf),
    ("recompile", spawn "xmonad --recompile; xmonad --restart;"),
    ("kill", kill1),
    ("refresh", refresh),
    ("quit-wm", io exitSuccess),
    ("notif-history-pop", spawn "qs ipc -c system-popups call notifications historyPop"),
    ("notif-close", spawn "qs ipc -c system-popups call notifications dismissLatest"),
    ("notif-close-all", spawn "qs ipc -c system-popups call notifications dismissAll"),
    ("notif-action", spawn "qs ipc -c system-popups call notifications invokeAction"),
    ("notif-dnd", spawn "qs ipc -c system-popups call notifications toggleDnd"),
    ("clip-to~/img.png", spawn $ cmdMaimSelect "~/img.png"),
    ("clip-to-feh", spawn $ cmdMaimSelect "/dev/stdout" ++ cmdPipeImgToClip ++ "&& xclip -selection clipboard -t image/png -o | feh -"),
    ("setactivesink", spawn "~/bin/setActiveSink"),
    ("tmuxattach", spawn "~/bin/tmuxattach.sh"),
    ("manPrompt", manPrompt (myXPConfig cfg)),
    ("optype", gsActionRunner (optypeCmds cfg) cfg),
    ("lock", spawn "xscreensaver-command -lock"),
    ("screen-off", spawn "screen-off"),
    ("hibernate", spawn "systemctl hibernate"),
    ("keyboard-layout: norwegian", spawn "setxkbmap no"),
    ("keyboard-layout: us-customzz", spawn "setxkbmap -layout us-customzz"),
    ("barPicker", spawn "bar-picker"),
    ("toggle-struts", sendMessage MD.ToggleStruts),
    ("toggle-bar", spawn "qs ipc -c system-popups call bar toggleVisible")
  ]

optypeCmds :: AConfig -> [([Char], X ())]
optypeCmds _ =
  [ ("ClipUsername", XUR.runInTerm alacrittyFloatingOpt "optype -c -u"),
    ("ClipPassword", XUR.runInTerm alacrittyFloatingOpt "optype -c -p"),
    ("Autofill", spawn "optype"),
    ("TypePassword", spawn "optype -p"),
    ("TypeUsername", spawn "optype -u")
  ]

passCmds :: AConfig -> [([Char], X ())]
passCmds cfg =
  [ ("ClipUsername", passClipUsernamePrompt (myXPConfig cfg)),
    ("ClipPassword", passClipPasswordPrompt (myXPConfig cfg)),
    ("Autofill", passAutofillPrompt (myXPConfig cfg)),
    ("TypePassword", passTypePasswordPrompt (myXPConfig cfg)),
    ("TypeUsername", passTypeUsernamePrompt (myXPConfig cfg)),
    ("Edit", passEditPrompt (myXPConfig cfg)),
    ("Show", passShowPrompt (myXPConfig cfg)),
    ("ClipOTP", passClipOTPPrompt (myXPConfig cfg)),
    ("TypeOTP", passTypeOTPPrompt (myXPConfig cfg)),
    ("AppendOTP", passAppendOTPPrompt (myXPConfig cfg)),
    ("InsertOTP", passInsertOTPPrompt (myXPConfig cfg)),
    ("GenerateNew", passGeneratePrompt "" (myXPConfig cfg)),
    ("GenerateNewNoSymbols", passGeneratePrompt "-n" (myXPConfig cfg)),
    ("GenerateExisting", passGeneratePrompt "--in-place" (myXPConfig cfg)),
    ("GenerateExistingNoSymbols", passGeneratePrompt "--in-place -n" (myXPConfig cfg))
  ]

data BrightnessCmd = Up | FullUp | Down | FullDown

cmdBrightness :: AConfig -> BrightnessCmd -> String
cmdBrightness cfg arg = hstNmCond cfg (HstNm "" "brightnessctl set " "xbacklight " "") ++ brightnessArg arg cfg

brightnessArg :: BrightnessCmd -> AConfig -> String
brightnessArg Up cfg = hstNmCond cfg (HstNm "" "+5%" "-inc 5%" "")
brightnessArg FullUp cfg = hstNmCond cfg (HstNm "" "100%" "-set 100%" "")
brightnessArg Down cfg = hstNmCond cfg (HstNm "" "5%-" "-dec 5%" "")
brightnessArg FullDown cfg = hstNmCond cfg (HstNm "" "1" "-set 0%" "")

cmdSetVolume :: String -> String
cmdSetVolume arg = "volume-fast.sh " ++ arg

cmdMaimSelect :: String -> String
cmdMaimSelect out = "maim --select --hidecursor --format png " ++ out

cmdPipeImgToClip :: String
cmdPipeImgToClip = " | xclip -selection clipboard -t image/png -i"

selectWindow :: AConfig -> X ()
selectWindow cfg =
  EM.selectWindow
    def
      { EM.sKeys = EM.AnyKeys [xK_r, xK_s, xK_t, xK_n, xK_e, xK_i],
        EM.bgCol = cl_bg cfg,
        EM.borderCol = cl_accent cfg,
        EM.txtCol = cl_fg cfg,
        EM.emFont = cl_font_very_big cfg
      }
    >>= (`whenJust` windows . W.focusWindow)

manipulateFloatLabel = "ManipulateFloat"

manipulateFloat :: MDL.Mode
manipulateFloat =
  MDL.mode manipulateFloatLabel $ \XConfig {modMask = modm} ->
    M.fromList
      [ ((modm, xK_h), withFocused (keysResizeWindow (-10, 0) (0, 0))),
        ((modm, xK_n), withFocused (keysResizeWindow (0, 10) (0, 0))),
        ((modm, xK_e), withFocused (keysResizeWindow (0, -10) (0, 0))),
        ((modm, xK_i), withFocused (keysResizeWindow (10, 0) (0, 0))),
        ((modm .|. shiftMask, xK_h), withFocused (keysResizeWindow (-20, 0) (0, 0))),
        ((modm .|. shiftMask, xK_n), withFocused (keysResizeWindow (0, 20) (0, 0))),
        ((modm .|. shiftMask, xK_e), withFocused (keysResizeWindow (0, -20) (0, 0))),
        ((modm .|. shiftMask, xK_i), withFocused (keysResizeWindow (20, 0) (0, 0))),
        ((0, xK_h), withFocused (keysMoveWindow (-10, 0))),
        ((0, xK_n), withFocused (keysMoveWindow (0, 10))),
        ((0, xK_e), withFocused (keysMoveWindow (0, -10))),
        ((0, xK_i), withFocused (keysMoveWindow (10, 0))),
        ((shiftMask, xK_h), withFocused (keysMoveWindow (-20, 0))),
        ((shiftMask, xK_n), withFocused (keysMoveWindow (0, 20))),
        ((shiftMask, xK_e), withFocused (keysMoveWindow (0, -20))),
        ((shiftMask, xK_i), withFocused (keysMoveWindow (20, 0)))
      ]

popupHintsLabel = "PopupHints"

popupHints :: MDL.Mode
popupHints =
  MDL.mode popupHintsLabel $ \_ ->
    M.fromList
      [ ((0, xK_v), spawn "qs ipc -c system-popups call popups toggle volume" >> MDL.setMode ""),
        ((0, xK_d), spawn "qs ipc -c system-popups call popups toggle disk" >> MDL.setMode ""),
        ((0, xK_m), spawn "qs ipc -c system-popups call popups toggle memory" >> MDL.setMode ""),
        ((0, xK_g), spawn "qs ipc -c system-popups call popups toggle gpu" >> MDL.setMode ""),
        ((0, xK_c), spawn "qs ipc -c system-popups call popups toggle cpu" >> MDL.setMode ""),
        ((0, xK_b), spawn "qs ipc -c system-popups call popups toggle battery" >> MDL.setMode ""),
        ((0, xK_t), spawn "qs ipc -c system-popups call popups toggle calendar" >> MDL.setMode ""),
        ((0, xK_n), spawn "qs ipc -c system-popups call popups toggle notification" >> MDL.setMode "")
      ]

manipulateSubLayoutLabel = "ManipulateSubLayout"

manipulateSubLayout :: MDL.Mode
manipulateSubLayout =
  MDL.mode manipulateSubLayoutLabel $ \XConfig {modMask = modm} ->
    M.fromList
      [ ((modm, xK_h), sendMessage $ pullGroup MD.L),
        ((modm, xK_n), sendMessage $ pullGroup MD.D),
        ((modm, xK_e), sendMessage $ pullGroup MD.U),
        ((modm, xK_i), sendMessage $ pullGroup MD.R),
        ((0, xK_m), withFocused (sendMessage . MergeAll)),
        ((0, xK_u), withFocused (sendMessage . UnMerge)),
        ((modm, xK_m), withFocused (sendMessage . MergeAll)),
        ((modm, xK_u), withFocused (sendMessage . UnMerge)),
        ((0, xK_n), onGroup W.focusDown'),
        ((0, xK_e), onGroup W.focusUp')
      ]

------------------------------------------------------------------------
-- Key bindings. Add, modify or remove key bindings here.
--
myKeys :: AConfig -> XConfig Layout -> M.Map (KeyMask, KeySym) (X ())
myKeys cfg conf@XConfig {XM.modMask = modm} =
  M.fromList $
    [ ((modm .|. shiftMask, xK_Return), spawn $ XM.terminal conf),
      ((0, xK_XF86AudioRaiseVolume), spawn $ cmdSetVolume "up"),
      ((0, xK_XF86AudioLowerVolume), spawn $ cmdSetVolume "down"),
      ((0, 0x1008FF12), spawn $ cmdSetVolume "mute"), -- XF86XK_AudioMute
      ((0, 0x1008FF16), spawn $ "playerctl previous"), -- XF86XK_AudioPrev
      ((0, 0x1008FF17), spawn $ "playerctl next"), -- Next
      ((0, 0x1008ff14), spawn $ "playerctl play-pause"), -- playSlashPause.. or just play
      ((0, xK_XF86MonBrightnessDown), spawn $ cmdBrightness cfg Down),
      ((modm, xK_XF86MonBrightnessDown), spawn $ cmdBrightness cfg FullDown),
      ((0, xK_XF86MonBrightnessUp), spawn $ cmdBrightness cfg Up),
      ((modm, xK_XF86MonBrightnessUp), spawn $ cmdBrightness cfg FullUp),
      ((0, xK_Print), spawn $ cmdMaimSelect "/dev/stdout" ++ cmdPipeImgToClip),
      ((modm .|. shiftMask, xK_v), spawn "screenrec"),
      ((modm .|. shiftMask, xK_s), spawn "screenrec-drag"),
      ((modm, xK_grave), gsActionRunner (passCmds cfg) cfg),
      ((modm, xK_q), kill1),
      ((modm, xK_w), spawn "~/bin/runner.sh"),
      ((modm, xK_f), selectWindow cfg),
      ((modm .|. shiftMask, xK_f), MDL.setMode manipulateFloatLabel),
      ((modm, xK_p), spawn "clipmenu"),
      ((modm, xK_g), gsWindowGoto cfg),
      ((modm .|. shiftMask, xK_g), gsClaudeGoto cfg),
      ((modm, xK_a), calculatorPrompt (myXPConfig cfg)),
      ((modm, xK_r), renameWorkspace (myXPConfig cfg)),
      ((modm .|. shiftMask, xK_r), resetWorkspaceNames),
      ((modm, xK_s), spawn "~/bin/openTerminalWithCurrentPwd.sh"),
      ((modm, xK_t), promote),
      ((modm, xK_d), sendMessage NextLayout),
      ((modm, xK_z), withFocused $ windows . (`W.float` W.RationalRect 0 0 1 1)),
      ((modm, xK_x), withFocused $ windows . W.sink),
      ((modm, xK_c), gsActionRunner (myCmds cfg conf) cfg),
      ((modm, xK_v), MDL.setMode manipulateSubLayoutLabel),
      ((modm, xK_b), spawn "qs ipc -c system-popups call notifications dismissLatest && qs ipc -c system-popups call popups hideAll"),
      ((modm, xK_j), MDL.setMode popupHintsLabel),
      ((modm, xK_y), spawn "~/bin/terminal.sh"),
      ((modm .|. shiftMask, xK_y), FN.toggleFloatAllNew >> FN.runLogHook),
      ((modm, xK_h), sendMessage Shrink),
      ((modm .|. shiftMask, xK_h), sendMessage MirrorShrink),
      ((modm .|. controlMask, xK_h), sendMessage FineShrink),
      ((modm, xK_n), BRNG.focusDown),
      ((modm .|. shiftMask, xK_n), windows W.swapDown),
      ((modm, xK_e), BRNG.focusUp),
      ((modm .|. shiftMask, xK_e), windows W.swapUp),
      ((modm, xK_i), sendMessage Expand),
      ((modm .|. shiftMask, xK_i), sendMessage MirrorExpand),
      ((modm .|. controlMask, xK_i), sendMessage FineExpand),
      ((modm, xK_o), namedScratchpadAction scratchpads "todo"),
      ((modm .|. shiftMask, xK_o), spawn "todofi.sh"),
      ((modm, xK_semicolon), namedScratchpadAction scratchpads "spotify"),
      ((modm, xK_oslash), namedScratchpadAction scratchpads "spotify"),
      ((modm, xK_equal), namedScratchpadAction scratchpads "authy"),
      ((modm, xK_aring), namedScratchpadAction scratchpads "authy"),
      ((modm, xK_period), windows W.focusMaster),
      ((modm, xK_m), sendMessage (IncMasterN (-1))),
      ((modm, xK_comma), sendMessage (IncMasterN 1)),
      ((modm, xK_slash), namedScratchpadAction scratchpads "mpv"),
      ((modm .|. shiftMask, xK_slash), namedScratchpadAction scratchpads "surfcam"),
      ((modm, xK_F1), namedScratchpadAction scratchpads "help"),
      ((modm, xK_Tab), nextWS),
      ((modm .|. shiftMask, xK_Tab), prevWS),
      ((modm, xK_minus), toggleWorkspaceBank)
    ]
      ++ [ ((m .|. modm, k), withBankWorkspace i f)
           | (i, k) <- zip [0 ..] workspaceKeys,
             (f, m) <-
               [ (toggleOrView, 0),
                 (windows . W.shift, shiftMask),
                 (swapWithCurrent, controlMask),
                 (windows . copy, mod1Mask)
               ]
         ]
      ++ [((modm, xK_u), focusUrgent)]

-- Uncomment for multi-screen setup:
-- mod-{l,u}, Switch to physical/Xinerama screens 1 or 2
-- mod-shift-{l,u}, Move client to screen 1 or 2
-- ++ [ ((m .|. modm, key), screenWorkspace sc >>= flip whenJust (windows . f))
--      | (key, sc) <- zip [xK_l, xK_u] [0 ..],
--        (f, m) <- [(W.view, 0), (W.shift, shiftMask)]
--    ]

resetWorkspaceNames :: X ()
resetWorkspaceNames = mapM_ (`setWorkspaceName` "") workspaceNames

-- `xmonadctl -a XMONAD_RENAME "5 money"` names workspace 5; "5" alone clears it.
renameFromClient :: String -> X ()
renameFromClient s
  | tag `elem` workspaceNames = setWorkspaceName tag (drop 1 rest)
  | otherwise = trace ("XMONAD_RENAME: bad request " ++ show s)
  where
    (tag, rest) = break (== ' ') s

workspaceNames :: [String]
workspaceNames = concat workspaceBanks

workspaceKeys :: [KeySym]
workspaceKeys = [xK_1 .. xK_9] ++ [xK_0]

------------------------------------------------------------------------
-- Mouse bindings: default actions bound to mouse events
myMouseBindings :: XConfig l -> M.Map (KeyMask, Button) (Window -> X ())
myMouseBindings XConfig {XM.modMask = modm} =
  M.fromList
    -- mod-button1, Set the window to floating mode and move by dragging
    [ ( (modm, button1),
        \w ->
          XM.focus w
            >> mouseMoveWindow w
            >> windows W.shiftMaster
      ),
      -- mod-button2, Raise the window to the top of the stack
      ((modm, button2), \w -> XM.focus w >> windows W.shiftMaster),
      -- mod-button3, Set the window to floating mode and resize by dragging
      ( (modm, button3),
        \w ->
          XM.focus w
            >> mouseResizeWindow w
            >> windows W.shiftMaster
      )
      -- you may also bind events to the mouse scroll wheel (button4 and button5)
    ]

------------------------------------------------------------------------
-- Window rules:
-- Execute arbitrary actions and WindowSet manipulations when managing
-- a new window. You can use this to, for example, always float a
-- particular program, or have a client always appear on a particular
-- workspace.
--
-- To find the property name associated with a program, use
-- > xprop | grep WM_CLASS
-- and click on the client you're interested in.
--
-- To match on the WM_NAME, you can use 'title' in the same way that
-- 'className' and 'resource' are used below.
--
myManageHook :: ManageHook
myManageHook =
  composeAll
    [ className =? "qutebrowser" --> unfloat,
      className =? "TeamViewer" --> unfloat,
      className =? floatingTermClass --> doFloat,
      className =? "zenity" --> doFloat,
      className =? "ripdrag" --> doCenterFloat,
      title =? "quickshell" --> doIgnore,
      className =? "Slack" --> doShift "0",
      className =? "Element" --> doShift "0",
      className =? "Signal" --> doShift "0",
      className =? "ViberPC" --> doShift "0",
      className =? "Weechat" --> doShift "0",
      className =? "discord" --> doShift "0"
    ]
    <+> FN.floatNextHook
    <+> namedScratchpadManageHook scratchpads
    <+> shiftToSpawnerWorkspace
  where
    unfloat = ask >>= doF . W.sink

main :: IO ()
main = do
  cfg <- getConfig
  xmonad
    . MDL.modal [manipulateFloat, manipulateSubLayout, popupHints]
    . workspaceNamesEwmh
    . withSurfcamRefloat
    . EWMH.ewmhFullscreen
    . EWMH.setEwmhActivateHook doAskUrgent . EWMH.ewmh
    . applyRefocusLastHooks
    . withUrgencyHookC BorderUrgencyHook {urgencyBorderColor = cl_alert cfg} urgencyConfig {suppressWhen = Focused}
    . MD.docks
    $ defaults cfg

applyRefocusLastHooks :: XConfig l -> XConfig (ModifiedLayout RefocusLastLayoutHook l)
applyRefocusLastHooks c =
  c
    { handleEventHook = handleEventHook c <+> refocusLastWhen isFloat,
      layoutHook = refocusLastLayoutHook $ layoutHook c
      -- , logHook         = logHook c <+> refocusLastLogHook
    }

-- A structure containing your configuration settings, overriding
-- fields in the default config. Any you don't override, will
-- use the defaults defined in xmonad/XMonad/Config.hs
--
defaults cfg =
  def
    { terminal = "alacritty",
      focusFollowsMouse = False,
      clickJustFocuses = False,
      borderWidth = 8,
      modMask = mod4Mask,
      XM.workspaces = workspaceNames,
      normalBorderColor = cl_bg cfg,
      focusedBorderColor = cl_accent cfg,
      keys = myKeys cfg,
      mouseBindings = myMouseBindings,
      layoutHook = myLayout cfg,
      manageHook = myManageHook,
      startupHook = publishQuickshellWorkspaceState <+> publishModalMode,
      handleEventHook = fixSteamFlicker <+> serverModeEventHookF "XMONAD_RENAME" renameFromClient,
      logHook = workspaceHistoryHook <+> hidePopupsOnFocusChange <+> publishQuickshellWorkspaceState <+> publishModalMode
    }
