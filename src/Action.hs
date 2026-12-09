{-# LANGUAGE ImplicitParams #-}
module Action (module Action, liftIO) where
import Control.Monad.Trans.State.Strict
    ( get, modify, put, StateT, runStateT )
import Control.Monad.Trans.Reader ( ask, ReaderT, runReaderT )
import Control.Monad.IO.Class
import Control.Monad.Trans.Class

import Node
import Environment
import Value
import Data.List.NonEmpty as L
import Data.ByteString (ByteString)
import Data.Hashable
import Data.Binary (Binary)

-- | An `IO` action together with its `Environment` context and `Task` to which it's attached.
-- Lowest level abstraction, used for actual evaluation once it's known that the task needs to be rebuilt
-- or for calculating task signature.
type Action vars t = StateT (Environment vars) (ReaderT (Task vars) IO) t
-- | An `Action` that can either fail or succeed and doesn't produce particular result value
type ActionTask vars = Action vars Bool
-- | An `Action` that generates an `EvalResult` and implicit dependencies represented by a list of (target, source) pairs
type ActionEval vars = (?target :: Node) => (Action vars) (EvalResult, [(Node, Node)])
-- | An `Action` to generate a signature for another action, to figure out if it needs to be rebuilt
type ActionSig vars = (Action vars) [ByteString]

-- | Represents actions needed to calculate action signatures and do actual builds for particular target(s)
-- from particular source(s). It's meant to be attached to those target nodes in `DepGraph` via `TaskList`
data Task vars where
    -- | This task can have multiple targets but in exchange no particular result can be extracted from it other than success or failure
    Task :: { targets :: L.NonEmpty Node, sources :: [Node], action :: ActionTask vars, sign :: ActionSig vars } -> Task vars
    -- | This task can have only one target node but also can produce a `Value` as result and a list of implict dependencies
    Evaluator :: { target :: Node, sources :: [Node], evaluator :: ActionEval vars, sign :: ActionSig vars} -> Task vars

instance Show (Task vars) where
    show (Task targets sources _ _) = "Task " <> show (L.toList targets) <> " -> " <> show sources
    show (Evaluator target sources _ _) = "Propagator " <> show target <> " -> " <> show sources

-- | Result of `Evaluator` task. Either a failure or existential wrapper for a `Value`
data EvalResult = forall a . (Value a, Binary a) => EvalResult a | ResultFailure
noResult = EvalResult ()
deriving instance Show EvalResult

instance Eq (Task vars) where
    (==) :: Task vars -> Task vars -> Bool
    (==) t1 t2 = L.head t1.targets == L.head t2.targets
instance Hashable (Task vars) where
    hashWithSalt salt (Task targets _ _ _) = hashWithSalt salt targets
    hashWithSalt salt (Evaluator target _ _ _) = hashWithSalt salt [target]

-- | Accessor for the `Task` within `Action` monad
gett :: Action vars (Task vars)
gett = lift ask
-- | Accessor for `Environment` within `Action` monad
getenv :: Action vars (Environment vars)
getenv = get
-- | Setter for `Environment` within `Action` monad
putenv :: Environment vars -> Action vars ()
putenv = put
-- | Modifier for `Environment` within `Action` monad
modenv :: (Environment vars -> Environment vars) -> Action vars ()
modenv = modify
-- | Unwrap the `Action` monad into `IO` action
runAction :: Environment vars -> Task vars -> Action vars a -> IO (a, Environment vars)
runAction env task action = runReaderT (runStateT action env) task
