module RoutingDuplexMiddleware (ModuleInfo, routes, storeRoutes, eraseStoredRoutes, execute, ExecuteResult, UnmatchedHandler(..), Config) where

import Prelude
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (throw)
import Effect.Unsafe (unsafePerformEffect)
import Erl.Atom (Atom, atom)
import Erl.Cowboy (Env)
import Erl.Cowboy.Req (Req, StatusCode(..))
import Erl.Cowboy.Req as Req
import Erl.Data.Map as Map
import Erl.Data.Tuple (Tuple2, tuple2, tuple3, uncurry2)
import Erl.ModuleName (NativeModuleName)
import Foreign (Foreign, unsafeFromForeign, unsafeToForeign)
import Foreign as Foreign
import Routing.Duplex (RouteDuplex, parse)
import Routing.Duplex.Parser (RouteError)
import Unsafe.Coerce (unsafeCoerce)

routesKey :: Atom
routesKey = atom "routes"

data UnmatchedHandler
  = CowboyRouterFallback
  | Default
  | DefaultHandler ModuleInfo

type Config a
  = { dispatch :: Req -> a -> Tuple2 Req (Either UnmatchedHandler ModuleInfo)
    , unmatched :: RouteError -> UnmatchedHandler
    }

type ModuleInfo
  = { mod :: NativeModuleName, args :: Foreign }

-- | Puts the routes themselves in the env. Ranch copies a listener's env into
-- | each of its connection supervisors and every connection process, and a
-- | generic route sum's closures grow with the square of its constructors, so
-- | a large table costs megabytes per connection: prefer `storeRoutes`.
routes :: forall t a. RouteDuplex t a -> Config a -> Env -> Env
routes r config env = Map.insert routesKey (Foreign.unsafeToForeign (InlineRoutes (Routes r config) :: RoutesEntry t a)) env

-- | Stores the routes once in persistent_term under the listener's name and
-- | puts only that name in the env, so nothing ranch copies grows with the
-- | table. Storing again under the same name replaces them.
storeRoutes :: forall t a. Atom -> RouteDuplex t a -> Config a -> Env -> Effect Env
storeRoutes name r config env = do
  putStoredRoutes name (Foreign.unsafeToForeign (Routes r config))
  pure $ Map.insert routesKey (Foreign.unsafeToForeign (StoredRoutes name :: RoutesEntry t a)) env

-- | Drops the routes `storeRoutes` kept for a listener; call once it has stopped.
foreign import eraseStoredRoutes :: Atom -> Effect Unit

foreign import putStoredRoutes :: Atom -> Foreign -> Effect Unit

foreign import getStoredRoutes :: Atom -> Effect Foreign

data Routes t a
  = Routes (RouteDuplex t a) (Config a)

data RoutesEntry t a
  = InlineRoutes (Routes t a)
  | StoredRoutes Atom

foreign import cowboyRouterExecute :: Req -> Env -> Effect ExecuteResult

foreign import data ExecuteResult :: Type

okResult :: Req -> Env -> ExecuteResult
okResult req env = unsafeCoerce $ tuple3 (atom "ok") req env

stopResult :: Req -> ExecuteResult
stopResult req = unsafeCoerce $ tuple2 (atom "stop") req

execute :: Req -> Env -> ExecuteResult
execute req env =
  unsafePerformEffect
    $ do
        case Map.lookup routesKey env of
          Nothing -> throw "No routes"
          Just entry -> do
            Routes duplex { dispatch, unmatched } <- case unsafeFromForeign entry of
              InlineRoutes inline -> pure inline
              StoredRoutes name -> unsafeFromForeign <$> getStoredRoutes name
            let
              pathAndQuery = case Req.qs req of
                "" -> Req.path req
                qs -> Req.path req <> "?" <> qs
            case parse duplex pathAndQuery of
              Right parsedRoute -> do
                flip uncurry2 (dispatch req parsedRoute) \req' dispatched -> case dispatched of
                  Left unmatched -> handleUnmatched unmatched
                  Right matched ->
                    let
                      env' = updateEnv matched env
                    in
                      pure $ okResult req' env'
              Left err -> handleUnmatched $ unmatched err
  where
  handleUnmatched = case _ of
    Default -> do
      req' <- Req.replyStatus (StatusCode 404) req
      pure $ stopResult req'
    DefaultHandler handler ->
      let
        env' = updateEnv handler env
      in
        pure $ okResult req env'
    CowboyRouterFallback -> cowboyRouterExecute req env

  updateEnv { mod, args } env' =
    Map.insert (atom "handler") (unsafeToForeign mod)
      $ Map.insert (atom "handler_opts") args
      $ env'
