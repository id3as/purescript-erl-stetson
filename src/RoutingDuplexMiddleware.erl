-module(routingDuplexMiddleware@foreign).
-export([cowboyRouterExecute/2, putStoredRoutes/2, getStoredRoutes/1, eraseStoredRoutes/1]).

cowboyRouterExecute(Req, Env) ->
  fun() ->
    cowboy_router:execute(Req,Env)
  end.

putStoredRoutes(Name, Routes) ->
  fun() -> persistent_term:put({stetson_routes, Name}, Routes) end.

getStoredRoutes(Name) ->
  fun() -> persistent_term:get({stetson_routes, Name}) end.

eraseStoredRoutes(Name) ->
  fun() -> _ = persistent_term:erase({stetson_routes, Name}), unit end.
