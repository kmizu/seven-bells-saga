module Draw
  ( label, box, boxAlpha, actor, actorAlpha, vfx, weaponIcon, drawTile
  , backdrop, backdropAt, foreground, portrait
  ) where

import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..))

foreign import ccall unsafe "game_label" cLabel :: CInt -> CInt -> CInt -> CInt -> CWString -> IO ()
foreign import ccall unsafe "game_box" cBox :: CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "game_box_alpha" cBoxAlpha :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_actor" cActor :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_actor_alpha" cActorAlpha :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_vfx" cVfx :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_weapon_icon" cWeaponIcon :: CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "tile_draw" cTileDraw :: CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_backdrop" cBackdrop :: CInt -> CInt -> IO ()
foreign import ccall unsafe "art_plate" cPlate :: CInt -> CInt -> CInt -> IO CInt
foreign import ccall unsafe "depth_back" cDepth :: CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "depth_front" cFront :: CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "art_portrait" cPortrait :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()

portrait :: Int -> Int -> Int -> Int -> Int -> Bool -> IO ()
portrait who x y width opacity faceOnly =
  cPortrait (i who) (i x) (i y) (i width) (i opacity) (if faceOnly then 1 else 0)

label :: Int -> Int -> Int -> Int -> String -> IO ()
label x y size color s = withCWString s (cLabel (i x) (i y) (i size) (i color))

box :: Int -> Int -> Int -> Int -> Int -> IO ()
box x y w h color = cBox (i x) (i y) (i w) (i h) (i color)

boxAlpha :: Int -> Int -> Int -> Int -> Int -> Int -> IO ()
boxAlpha x y w h color alpha = cBoxAlpha (i x) (i y) (i w) (i h) (i color) (i alpha)

actor :: Int -> Int -> Int -> Int -> Int -> Int -> IO ()
actor who x y scale pose frame = cActor (i who) (i x) (i y) (i scale) (i pose) (i frame)

actorAlpha :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO ()
actorAlpha who x y scale pose frame alpha =
  cActorAlpha (i who) (i x) (i y) (i scale) (i pose) (i frame) (i alpha)

vfx :: Int -> Int -> Int -> Int -> Int -> Int -> IO ()
vfx kind x y color size frame = cVfx (i kind) (i x) (i y) (i color) (i size) (i frame)

weaponIcon :: Int -> Int -> Int -> Bool -> IO ()
weaponIcon kind x y sel = cWeaponIcon (i kind) (i x) (i y) (if sel then 1 else 0)

drawTile :: Int -> Int -> Int -> Int -> IO ()
drawTile tid sx sy frame = cTileDraw (i tid) (i sx) (i sy) (i frame)

backdrop :: Int -> Int -> IO ()
backdrop scene frame = backdropAt scene frame 480 340

backdropAt :: Int -> Int -> Int -> Int -> IO ()
backdropAt scene frame x y = do
  loaded <- cPlate (i scene) (i x) (i y)
  if loaded==0 then cBackdrop (i scene) (i frame) else pure ()
  cDepth (i scene) (i frame) (i x) (i y)

foreground :: Int -> Int -> Int -> Int -> IO ()
foreground scene frame x y = cFront (i scene) (i frame) (i x) (i y)

i :: Int -> CInt
i = fromIntegral
