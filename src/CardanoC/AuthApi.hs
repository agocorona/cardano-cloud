{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, DeriveGeneric, DeriveAnyClass #-}
-- | The endpoints of authentication of Cardano Cloud, over "Transient.TLS.Auth":
--
-- * @login@: a browser sends an API key (POST body) and gets the session cookie
-- * @logout@
-- * @createKey@: a POST with 'NewKey'; scopes are separated by commas, 0 hours is no expiration. The key is in the response, once
-- * @listKeys@, @revokeKey@
-- * @walletLogin@ and @signLogin@: login with a CIP-30 wallet, see 'walletService'
--
-- The management of keys needs the scope @keys@. A key can only give scopes that the caller has, and only the scope @*@ can
-- make keys for other owners or revoke the keys of others.
module CardanoC.AuthApi (authService, walletService, openAuthDefault, NewKey(..), SignLogin(..)) where

import Transient.Base
import Transient.Move
import Transient.Move.Web
import Transient.TLS.Auth
import Transient.TLS.CIP30
import qualified Data.Text as T
import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import System.Directory (createDirectoryIfMissing)
import Data.Aeson (ToJSON, FromJSON)
import Data.Default
import GHC.Generics (Generic)
import Data.Typeable
import Transient.Loggable


-- | The store of keys in @syncDB/auth.db@, next to the rest of the persistent state. The first time there are no keys, so an
-- administrator key is made and written to the standard output, once.
openAuthDefault :: IO Auth
openAuthDefault = do
  createDirectoryIfMissing True "syncDB"
  auth <- openAuth "syncDB/auth.db"
  empty' <- isEmptyAuth auth
  when empty' $ do
    key <- createKey auth "admin" ["*"] Nothing
    putStrLn $ "ADMIN API KEY (shown only now, keep it): " ++ key
  return auth

-- | The management of API keys: "Transient.TLS.Auth.authManagement"
authService :: Auth -> Cloud ()
authService = authManagement

-- | What the browser has to sign to prove its wallet
data SignLogin = SignLogin { address :: String, text :: String }
  deriving (Show, Generic, ToJSON, FromJSON)

-- | Login with a CIP-30 wallet ("Transient.TLS.CIP30"), in two steps of the same flow:
--
-- * @walletLogin@: the browser sends a reward address (hex) and gets 'SignLogin' with the text to sign
-- * @signLogin@: the browser answers @\<COSE_Sign1 hex>:\<COSE_Key hex>@, the result of @api.signData@. If it proves the
--   address, there is a session cookie for the owner @stake:\<hex>@ with the given scopes
walletService :: Auth -> Challenges -> String -> [String] -> Cloud ()
walletService auth challenges domain scopes' = publish True "General" $ do
  POSTData (addr :: String) <- minput "walletLogin" ("address (hex) of your wallet reward address" :: String)
  txt <- onAll $ liftIO $ issue challenges domain addr
  POSTData (answer :: String) <- minput "signLogin" (SignLogin addr txt)
  let (sig, key) = break (== ':') answer
  ok <- onAll $ (walletLogin auth challenges scopes' addr sig (drop 1 key) >> return True) <|> return False
  moutput (if ok then "logged in" else "the signature does not prove that address" :: String)
