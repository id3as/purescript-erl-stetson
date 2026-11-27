-module(test_main@foreign).
-export([startup/0, protocolOptionsWords/1]).

startup() -> fun() ->
  {ok, _} = application:ensure_all_started(cowboy)
end.

protocolOptionsWords(Name) -> fun() ->
  Words = erts_debug:flat_size(ranch:get_protocol_options(binary_to_atom(Name))),
  io:format(user, "protocol options of ~s: ~p words~n", [Name, Words]),
  Words
end.
