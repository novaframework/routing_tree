-module(routing_tree_app).
-moduledoc "Application callback module; starts `routing_tree_sup`, which has no children.".

-behaviour(application).

-export([start/2, stop/1]).

-doc false.
start(_StartType, _StartArgs) ->
    routing_tree_sup:start_link().

-doc false.
stop(_State) ->
    ok.

%% internal functions
