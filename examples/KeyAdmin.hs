{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- | Example: API keys, users and passwords managed from the HTML console, and endpoints that need them.
--
-- > keyadmin --start localhost:8099
--
-- Run it in a directory with @static/@ (the console). The first time, an administrator key is printed. Open
-- http://localhost:8099 and, in the console:
--
-- 1. @login@ with the administrator key (it sets the session cookie)
-- 2. @createKey@ makes keys for other owners with the scopes you choose (for instance @read@); the key is shown once
-- 3. @listKeys@ and @revokeKey@ show and revoke keys
--
-- The endpoints @whoami@ (any valid key or session) and @reports@ (scope @read@) show what a key can do. A program
-- can use a key with @Authorization: Bearer \<key>@.
module Main (main) where

import Transient.Base
import Transient.Move
import Transient.Move.Utils
import Transient.Move.Web
import Transient.TLS.Auth
import CardanoC.AuthApi
import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class (liftIO)

main :: IO ()
main = void $ keep $ initNode $ do
  auth <- onAll $ liftIO openAuthDefault
  -- the reset codes are written to this console, to try it without a mail server
  onAll $ liftIO $ setMailer auth consoleMailer
  -- anybody can sign up, proving his email; the new users can read
  onAll $ liftIO $ setSignUp auth ["read"]
  authStart ["Examples"] <|> authService auth <|> publicEndpoints auth

-- | Endpoints that answer to the principal: the first for anyone with a valid key, the second only with the scope @read@
publicEndpoints :: Auth -> Cloud ()
publicEndpoints auth = foldr1 (<|>) $ map (publish True "Examples") [reports, whoami]
  where
  whoami = do
    POSTData (_ :: String) <- minput "whoami" (helpAuth Nothing "Who am I" "Example endpoint. Answers with the owner and the scopes of the key or session that calls it. It needs no data: just press Send." [] [])
    answer Nothing $ \p -> "owner " ++ owner p ++ ", scopes " ++ show (scopes p)

  reports = do
    POSTData (_ :: String) <- minput "reports" (helpAuth (Just "read") "Reports (example)" "Example endpoint that only works with the scope 'read': try it with a key with and without that scope. It needs no data: just press Send." [] [])
    answer (Just "read") $ \p -> "report for " ++ owner p

  -- an unauthorized caller gets an answer, a stopped branch would leave the browser waiting
  answer need k = do
    mp <- onAll $ (Just <$> (authenticate auth <* maybe (return ()) requireScope need)) <|> return Nothing
    maybe (local (setStatus 401) >> moutput ("unauthorized" :: String)) (moutput . k) mp
