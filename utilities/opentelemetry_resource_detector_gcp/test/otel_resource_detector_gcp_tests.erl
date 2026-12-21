-module(otel_resource_detector_gcp_tests).

-include_lib("eunit/include/eunit.hrl").

compute_engine_test() ->
    Responses = #{
        <<"instance/machine-type">> => <<"projects/123/machineTypes/e2-medium">>,
        <<"project/project-id">> => <<"sample-project">>,
        <<"instance/id">> => <<"9876543210987654321">>,
        <<"instance/name">> => <<"web-1">>,
        <<"instance/hostname">> => <<"web-1.internal">>,
        <<"instance/zone">> => <<"projects/123/zones/us-central1-a">>
    },
    ?assertEqual(#{
        'cloud.provider' => <<"gcp">>,
        'cloud.platform' => <<"gcp_compute_engine">>,
        'cloud.account.id' => <<"sample-project">>,
        'cloud.region' => <<"us-central1">>,
        'cloud.availability_zone' => <<"us-central1-a">>,
        'host.type' => <<"e2-medium">>,
        'host.id' => <<"9876543210987654321">>,
        'host.name' => <<"web-1">>,
        'gcp.gce.instance.name' => <<"web-1">>,
        'gcp.gce.instance.hostname' => <<"web-1.internal">>
    }, detect(Responses)).

partial_metadata_test() ->
    ?assertEqual(#{
        'cloud.provider' => <<"gcp">>,
        'cloud.platform' => <<"gcp_compute_engine">>,
        'host.type' => <<"e2-medium">>
    }, detect(#{
        <<"instance/machine-type">> => <<"e2-medium\n">>,
        <<"instance/id">> => <<" ">>,
        <<"instance/zone">> => <<"malformed">>,
        <<"instance/name">> => {200, [], <<"unverified">>}
    })).

unrecognized_metadata_test_() ->
    Fixtures = [
        {"missing metadata flavor", {200, [], <<"e2-medium">>}},
        {"unexpected metadata flavor", {200, ["Metadata-Flavor: Other\r\n"], <<"e2-medium">>}},
        {"not found", {404, [], <<"Not Found">>}},
        {"redirect", {302, ["Location: /redirect\r\n"], <<>>}},
        {"blank machine type", <<" ">>},
        {"invalid text", <<255>>},
        {"missing resource name", <<"machineTypes/">>},
        {"closed connection", disconnect},
        {"unresponsive endpoint", stall}
    ],
    [{Description, ?_assertEqual(#{}, detect(#{<<"instance/machine-type">> => Reply}))}
     || {Description, Reply} <- Fixtures].

detect(Responses) ->
    {ok, _} = application:ensure_all_started(inets),
    {ok, Listen} = gen_tcp:listen(0, [binary, {ip, {127,0,0,1}},
                                     {packet, http_bin}, {active, false}]),
    {ok, Port} = inet:port(Listen),
    Server = spawn_link(fun() -> serve(Listen, Responses) end),
    try
        Url = "http://127.0.0.1:" ++ integer_to_list(Port),
        Resource = otel_resource_detector_gcp:get_resource(#{metadata_endpoint => Url}),
        otel_attributes:map(otel_resource:attributes(Resource))
    after
        unlink(Server),
        exit(Server, kill),
        gen_tcp:close(Listen)
    end.

serve(Listen, Responses) ->
    {ok, Socket} = gen_tcp:accept(Listen),
    {ok, {http_request, 'GET', {abs_path, <<"/computeMetadata/v1/", Path/binary>>}, _}} =
        gen_tcp:recv(Socket, 0, 2000),
    true = google_header(Socket, false),
    Reply = maps:get(Path, Responses, {404, [], <<>>}),
    respond(Socket, Reply),
    gen_tcp:close(Socket),
    serve(Listen, Responses).

google_header(Socket, Found) ->
    case gen_tcp:recv(Socket, 0, 2000) of
        {ok, {http_header, _, Key, _, Value}} when is_binary(Key) ->
            Match = string:lowercase(Key) =:= <<"metadata-flavor">> andalso Value =:= <<"Google">>,
            google_header(Socket, Found orelse Match);
        {ok, {http_header, _, _, _, _}} ->
            google_header(Socket, Found);
        {ok, http_eoh} ->
            Found
    end.

respond(Socket, disconnect) ->
    gen_tcp:close(Socket);
respond(_Socket, stall) ->
    %% EUnit will time out if the client fails to enforce its own deadline.
    receive stop -> ok end;
respond(Socket, Body) when is_binary(Body) ->
    respond(Socket, {200, ["Metadata-Flavor: Google\r\n"], Body});
respond(Socket, {Code, Headers, Body}) ->
    gen_tcp:send(Socket, ["HTTP/1.1 ", integer_to_list(Code), " Fixture\r\n",
                          Headers, "Connection: close\r\nContent-Length: ",
                          integer_to_list(byte_size(Body)), "\r\n\r\n", Body]).
