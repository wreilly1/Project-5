module Password where

import Control.Monad.State

newtype PwdOp a = PwdOp (State (Maybe String) a)
    deriving (Functor, Applicative, Monad)

setPassword :: String -> PwdOp ()
setPassword pwd = PwdOp $ put (Just pwd)

checkPassword :: String -> PwdOp Bool
checkPassword pwd = PwdOp $ do
    currentPwd <- get
    return $ case currentPwd of
        Just storedPwd -> storedPwd == pwd
        Nothing -> False

runPwdOp :: PwdOp a -> a
runPwdOp (PwdOp action) = evalState action Nothing





