module Z.WM.Keysym
  ( Keysym
  , keysym'Alt_L
  , keysym'Alt_R
  , keysym'Control_L
  , keysym'Control_R
  , keysym'Down
  , keysym'Hyper_L
  , keysym'Hyper_R
  , keysym'Left
  , keysym'Meta_L
  , keysym'Meta_R
  , keysym'Return
  , keysym'Right
  , keysym'Shift_L
  , keysym'Shift_R
  , keysym'Super_L
  , keysym'Super_R
  , keysym'Tab
  , keysym'Up
  , keysym'fromName
  , keysym'grave
  , keysym'isAlt
  , keysym'isCtrl
  , keysym'isMeta
  , keysym'isShift
  , keysym'minus
  , keysym'quoteleft
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Z.Z.HashSet (hs'collect, hs'has)

type Keysym =
  { keysym :: Int
  , unicode :: Int
  , status :: String
  , names :: Array String
  }

keysym'mk :: Int -> Int -> String -> Array String -> Keysym
keysym'mk keysym unicode status names = { keysym, unicode, status, names }

keysym'fromName :: String -> Maybe Keysym
keysym'fromName = js_keysym_fromName Nothing Just

mkIs :: Array Keysym -> Int -> Boolean
mkIs a = flip hs'has $ hs'collect $ _.keysym <$> a

keysym'isShift :: Int -> Boolean
keysym'isShift = mkIs [ keysym'Shift_L, keysym'Shift_R ]

keysym'isCtrl :: Int -> Boolean
keysym'isCtrl = mkIs [ keysym'Control_L, keysym'Control_R ]

keysym'isAlt :: Int -> Boolean
keysym'isAlt = mkIs [ keysym'Alt_L, keysym'Alt_R ]

keysym'isMeta :: Int -> Boolean
keysym'isMeta = mkIs
  [ keysym'Meta_L
  , keysym'Meta_R
  , keysym'Super_L
  , keysym'Super_R
  , keysym'Hyper_L
  , keysym'Hyper_R
  ]

keysym'Left :: Keysym
keysym'Left = keysym'mk 65361 0 "f" [ "Left" ]

keysym'Up :: Keysym
keysym'Up = keysym'mk 65362 0 "f" [ "Up" ]

keysym'Right :: Keysym
keysym'Right = keysym'mk 65363 0 "f" [ "Right" ]

keysym'Down :: Keysym
keysym'Down = keysym'mk 65364 0 "f" [ "Down" ]

keysym'Tab :: Keysym
keysym'Tab = keysym'mk 65289 9 "f" [ "Tab" ]

keysym'Return :: Keysym
keysym'Return = keysym'mk 65293 13 "f" [ "Return" ]

keysym'grave :: Keysym
keysym'grave = keysym'mk 96 96 "." [ "grave", "quoteleft" ]

keysym'quoteleft :: Keysym
keysym'quoteleft = keysym'mk 96 96 "." [ "grave", "quoteleft" ]

keysym'minus :: Keysym
keysym'minus = keysym'mk 45 45 "." [ "minus" ]

keysym'Shift_L :: Keysym
keysym'Shift_L = keysym'mk 65505 0 "f" [ "Shift_L" ]

keysym'Shift_R :: Keysym
keysym'Shift_R = keysym'mk 65506 0 "f" [ "Shift_R" ]

keysym'Control_L :: Keysym
keysym'Control_L = keysym'mk 65507 0 "f" [ "Control_L" ]

keysym'Control_R :: Keysym
keysym'Control_R = keysym'mk 65508 0 "f" [ "Control_R" ]

keysym'Alt_L :: Keysym
keysym'Alt_L = keysym'mk 65513 0 "f" [ "Alt_L" ]

keysym'Alt_R :: Keysym
keysym'Alt_R = keysym'mk 65514 0 "f" [ "Alt_R" ]

keysym'Meta_L :: Keysym
keysym'Meta_L = keysym'mk 65511 0 "f" [ "Meta_L" ]

keysym'Meta_R :: Keysym
keysym'Meta_R = keysym'mk 65512 0 "f" [ "Meta_R" ]

keysym'Super_L :: Keysym
keysym'Super_L = keysym'mk 65515 0 "f" [ "Super_L" ]

keysym'Super_R :: Keysym
keysym'Super_R = keysym'mk 65516 0 "f" [ "Super_R" ]

keysym'Hyper_L :: Keysym
keysym'Hyper_L = keysym'mk 65515 0 "f" [ "Hyper_L" ]

keysym'Hyper_R :: Keysym
keysym'Hyper_R = keysym'mk 65516 0 "f" [ "Hyper_R" ]

foreign import js_keysym_fromName
  :: Maybe Keysym -> (Keysym -> Maybe Keysym) -> String -> Maybe Keysym