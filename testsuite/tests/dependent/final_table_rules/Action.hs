module Action (Result, act) where
import Rule

newtype Result = Result Hidden

act :: IO Result
act = pure (Result (Hidden ()))
