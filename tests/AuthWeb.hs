{-# LANGUAGE OverloadedStrings #-}
-- The endpoints of authentication over real HTTP, without a Cardano node.
--   authweb --start localhost:8099      (writes the admin key to /tmp/authweb.key)
import Transient.Base
import Transient.Move
import Transient.Move.Utils
import Transient.Console
import CardanoC.AuthApi
import Transient.TLS.Auth
import Transient.TLS.CIP30
import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class

main = void $ keep $ initNode $ do
  auth <- onAll $ liftIO $ do
    a <- memoryAuth
    createKey a "admin" ["*"] Nothing >>= writeFile "/tmp/authweb.key"
    return a
  challenges <- onAll $ liftIO newChallenges
  authService auth <|> walletService auth challenges "localhost:8104" ["wallet"]
