{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Skat.WebSocketServer where

import qualified Network.WebSockets as WS
import Control.Concurrent
import Control.Exception
import Control.Monad
import Control.Monad.Reader
import Control.Monad.State
import Control.Monad.IO.Class

import Data.CaseInsensitive (original)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BS8
import Data.Maybe

import Skat.Utils (toString)

data ServerState = ServerState { clients :: Clients
                               , queue :: Clients }


newtype Server a = Server { unServer :: ReaderT (MVar ServerState) IO a }
                   deriving (Monad, MonadIO, Functor, Applicative,
                             MonadReader (MVar ServerState))

runServer :: Server a -> MVar ServerState -> IO a
runServer (Server action) var = runReaderT action var

instance MonadState ServerState Server where
    get = execute get
    put = execute . put

-- | dangerous shitty function
-- enables to run state operations on an mvar of a reader monad
execute :: (MonadIO m, MonadReader (MVar r) m) => StateT r m a -> m a
execute manipulation = do
    var <- ask
    state <- liftIO $ takeMVar var
    (a, state') <- runStateT manipulation state
    liftIO $ putMVar var state'
    return a

addClient :: String -> WS.Connection -> ServerState -> ServerState
addClient key conn ss = ss { clients = (key, conn) : cls }
    where cls = clients ss

removeClient :: String -> ServerState -> ServerState
removeClient key ss = ss { clients = filter ((/=key) . fst) cls }
    where cls = clients ss

queueClient :: String -> WS.Connection -> ServerState -> ServerState
queueClient key conn ss = ss { queue = (key, conn) : cls }
    where cls = queue ss

type Clients = [(String, WS.Connection)]

instance Show WS.Connection where
    show _ = "a connection"

send :: WS.Connection -> String -> IO ()
send conn s = WS.sendTextData conn (BS8.pack s)

receive :: WS.Connection -> IO String
receive conn = BS8.unpack <$> WS.receiveData conn

currentClients :: Server Clients
currentClients = do
    ss <- execute get
    return $ clients ss

runDebugServer :: String -> Int -> IO (MVar ServerState)
runDebugServer address port = do
    state <- newMVar (ServerState [] [])
    forkIO $ WS.runServer address port (application onLogin state)
    return state

onLogin :: Server ()
onLogin = do
    liftIO $ putStrLn "a new client joined" 
    cls <- currentClients
    uncurry lobby $ head cls

lobby :: String -> WS.Connection -> Server ()
lobby key conn = do
    msg <- liftIO $ receive conn
    case msg of
        "hi" -> liftIO $ send conn "hi client"
        "queue" -> do
            qu <- gets queue
            liftIO $ send conn "ok, put you in the queue"
            liftIO $ putStrLn "client queued up"
            if length qu >= 3
                then do
                    let ps = take 3 qu
                    liftIO $ putStrLn "3 players in queue, starting a game"
                    --forkIO $ onlineMatch (ps !! 0) (ps !! 1) (ps !! 2)
                else return ()
            modify $ queueClient key conn
    lobby key conn

application :: Server () -> MVar ServerState -> WS.PendingConnection -> IO ()
application onlogin stateVar pending = do
    conn <- WS.acceptRequest pending
    WS.forkPingThread conn 30
    print $ WS.pendingRequest pending
    let headers = WS.requestHeaders $ WS.pendingRequest pending
        hs = map (\(k, v) -> (toString (original k), toString v)) headers
        key = fromMaybe "" $ lookup "Sec-WebSocket-Key" hs
    putStrLn "new connection"
    let disconnect = flip runServer stateVar $ do
            modify $ removeClient key
            liftIO $ putStrLn "client disconnected"
    flip finally disconnect $ flip runServer stateVar $ do
        modify $ addClient key conn
        onlogin
        liftIO $ forever $ threadDelay 1000
