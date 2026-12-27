module Main (main) where

import Data.Maybe (fromMaybe)
import RedTetris.Server (Config (..), serve)
import System.Environment (lookupEnv)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Text.Read (readMaybe)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  port <- maybe 4433 (fromMaybe (error "PORT must be a number") . readMaybe) <$> lookupEnv "PORT"
  clientDirectory <- fromMaybe "../client/dist" <$> lookupEnv "CLIENT_DIR"
  serve Config {port, clientDirectory}
