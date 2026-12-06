module Main (main) where

import Battle (battleCue)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, catch)
import Control.Monad (when)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..))
import GHC.Clock (getMonotonicTimeNSec)
import Journey
import Paths_ashbell (getDataFileName)
import Screen (render)
import System.Directory
import System.Environment (getExecutablePath)
import System.FilePath ((</>), takeDirectory)
import System.IO (readFile')
import Text.Read (readMaybe)

foreign import ccall unsafe "game_caption" setCaption :: CWString -> IO ()
foreign import ccall unsafe "game_icon" setIcon :: CWString -> IO ()
foreign import ccall unsafe "art_load" loadArt :: CWString -> IO CInt
foreign import ccall unsafe "game_open" openWindow :: IO CInt
foreign import ccall unsafe "game_poll" poll :: IO CInt
foreign import ccall unsafe "game_active" active :: IO CInt
foreign import ccall unsafe "game_pressed" pressedKeys :: IO CInt
foreign import ccall unsafe "game_held" heldKeys :: IO CInt
foreign import ccall unsafe "game_present" present :: IO ()
foreign import ccall unsafe "game_music" playFile :: CWString -> IO CInt
foreign import ccall unsafe "game_cue" playCue :: CInt -> IO ()

main :: IO ()
main = do
  exe <- getExecutablePath
  let beside = takeDirectory exe </> "assets"
  portable <- doesFileExist (beside </> "field.wav")
  sounds <- if portable then pure beside else takeDirectory <$> getDataFileName ("assets" </> "field.wav")
  dir <- getXdgDirectory XdgData "AshenRingChronicles"
  let save = dir </> "historia_2d.sav"
  saved <- catch (readMaybe <$> readFile' save) (\(_ :: IOException) -> pure Nothing)
  opened <- openWindow
  when (opened == 0) (fail "Could not create Ashen Ring Chronicles game window")
  withCWString (sounds </> "ashbell.ico") setIcon
  _ <- withCWString sounds loadArt
  loop sounds save "" (initial saved)

track :: World -> FilePath
track w | muted w = ""
track w = case phase w of
  Fight eid _ | eid `elem` [1, 2, 3, 9] -> "boss.wav"
              | otherwise               -> "battle.wav"
  Fallen _        -> ""
  Talk Epilogue _ -> "ending.wav"
  Credits         -> "ending.wav"
  _               -> "field.wav"

loop :: FilePath -> FilePath -> FilePath -> World -> IO ()
loop sounds save previous w = do
  started <- getMonotonicTimeNSec
  running <- poll
  when (running /= 0) $ do
    focused <- active
    keys <- fromIntegral <$> pressedKeys
    held <- fromIntegral <$> heldKeys
    let next = if focused /= 0 then step held keys w else w
        music = if focused /= 0 then track next else ""
    when (sceneTitle next /= sceneTitle w) $
      withCWString ("蒼鐘のイストリア　｜　" ++ sceneTitle next) setCaption
    when (music /= previous) $ do
      _ <- withCWString (if null music then "" else sounds </> music) playFile
      pure ()
    when (checkpoint next /= checkpoint w) $
      case checkpoint next of
        Just r -> catch (storeCheckpoint save r) (\(_ :: IOException) -> pure ())
        Nothing -> pure ()
    when (focused /= 0 && not (muted next)) $ case phase next of
      Fight _ b | battleCue b /= 0 -> playCue (fromIntegral (battleCue b))
      _ | has keys 16 || has keys 128 || has keys 512 || has keys 1024 -> playCue 6
      _ -> pure ()
    render next
    present
    ended <- getMonotonicTimeNSec
    threadDelay (max 0 (16667 - fromIntegral ((ended - started) `div` 1000)))
    loop sounds save music next

storeCheckpoint :: FilePath -> Route -> IO ()
storeCheckpoint save r = do
  createDirectoryIfMissing True (takeDirectory save)
  writeFile (save ++ ".tmp") (show r)
  renameFile (save ++ ".tmp") save

sceneTitle :: World -> String
sceneTitle w = case phase w of
  Title           -> "タイトル"
  Chapter loc _   -> let (nat, n, _, _) = placeInfo loc in nat ++ " " ++ n
  WorldMap _      -> "アルカディア大陸 ワールドマップ"
  Shop _          -> "鍛冶屋"
  Menu {}         -> "8人編成・陣形・記録"
  Skit {}         -> "スキット"
  Talk Epilogue _ -> "帰還"
  Talk _ _        -> "物語"
  Walk            -> let (_, n, _, _) = placeInfo (place (route w)) in n
  Fight 9 _       -> "最終決戦・帝国重装審問官"
  Fight 1 _       -> "第一の蒼鐘・潮呑みの主"
  Fight 2 _       -> "第二の蒼鐘・帝国鉄衛機兵"
  Fight 3 _       -> "第三の蒼鐘・星鐘の鎖霊"
  Fight _ _       -> "交戦"
  Fallen _        -> "再戦"
  Credits         -> "蒼鐘のイストリア"
