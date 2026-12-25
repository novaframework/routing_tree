%% Method, Module, Function-record
-doc """
Tree options. Both keys are optional. Only `use_strict` is read by
`routing_tree:new/1`; it defaults to `false`.
""".
-type options() :: #{
                     convert_to_binary => boolean(),
                     use_strict => boolean()
                    }.


-record(node_comp, {
                    comparator = '_' :: '_' | binary(),
                    value = undefined :: any()
                   }).

-record(node, {
               segment = <<>>,
               value = [] :: [#node_comp{}],
               children = [] :: [#node{}],
               is_binding = false :: boolean(), %% Indicates if this path has any bindings (Eg /:binding)
               is_wildcard = false :: boolean() %% Indicates if this is a '...'-path
              }).

-record(routing_tree, {
                       tree = [] :: [#node{}]
                      }).

-record(host_tree, {
                    hosts = [] :: [{Host :: binary() | '_', Tree :: #routing_tree{}}],
                    options = #{
                                use_strict => false
                               }
                   }).

-doc "A routing tree per host, as returned by `routing_tree:new/0` and `routing_tree:insert/5`.".
-type host_tree() :: #host_tree{}.
-doc "The route nodes stored for one host.".
-type routing_tree() :: #routing_tree{}.
-export_type([options/0, host_tree/0, routing_tree/0]).
