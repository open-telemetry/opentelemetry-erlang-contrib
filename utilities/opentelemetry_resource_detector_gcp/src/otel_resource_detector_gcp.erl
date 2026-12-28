-module(otel_resource_detector_gcp).
-behaviour(otel_resource_detector).

-include_lib("opentelemetry_semantic_conventions/include/incubating/attributes/host_attributes.hrl").
-include_lib("opentelemetry_semantic_conventions/include/incubating/attributes/cloud_attributes.hrl").
-include_lib("opentelemetry_semantic_conventions/include/incubating/attributes/gcp_attributes.hrl").

-export([get_resource/1]).

-define(METADATA_ENDPOINT, "http://169.254.169.254").

-spec get_resource(term()) -> otel_resource:t().
get_resource(Config) ->
    Endpoint = case Config of
        #{metadata_endpoint := Url} -> Url;
        _ -> ?METADATA_ENDPOINT
    end,
    Base = Endpoint ++ "/computeMetadata/v1/",
    %% The machine-type endpoint distinguishes Compute Engine from services
    %% that expose only the common Google metadata endpoints.
    case basename(metadata(Base, "instance/machine-type")) of
        undefined ->
            otel_resource:create([]);
        MachineType ->
            Name = metadata(Base, "instance/name"),
            Attrs = [
                {?CLOUD_PROVIDER, <<"gcp">>},
                {?CLOUD_PLATFORM, <<"gcp_compute_engine">>},
                {?CLOUD_ACCOUNT_ID, metadata(Base, "project/project-id")},
                {?HOST_TYPE, MachineType},
                {?HOST_ID, metadata(Base, "instance/id")},
                {?HOST_NAME, Name},
                {?GCP_GCE_INSTANCE_NAME, Name},
                {?GCP_GCE_INSTANCE_HOSTNAME, metadata(Base, "instance/hostname")}
                | location(basename(metadata(Base, "instance/zone")))
            ],
            otel_resource:create([{K, V} || {K, V} <- Attrs, V =/= undefined])
    end.

metadata(Base, Path) ->
    Request = {Base ++ Path, [{"Metadata-Flavor", "Google"}]},
    Options = [{timeout, 500}, {connect_timeout, 500}, {autoredirect, false}],
    case httpc:request(get, Request, Options, [{body_format, binary}]) of
        {ok, {{_, 200, _}, Headers, Body}} ->
            case proplists:get_value("metadata-flavor", Headers) of
                "Google" -> metadata_value(Body);
                _ -> undefined
            end;
        _ ->
            undefined
    end.

metadata_value(Body) ->
    case unicode:characters_to_binary(Body) of
        Text when is_binary(Text) ->
            case string:trim(Text) of
                <<>> -> undefined;
                Value -> Value
            end;
        _ -> undefined
    end.

basename(undefined) ->
    undefined;
basename(Path) ->
    case lists:last(binary:split(Path, <<"/">>, [global])) of
        <<>> -> undefined;
        Name -> Name
    end.

location(undefined) ->
    [];
location(Zone) ->
    case binary:split(Zone, <<"-">>, [global]) of
        [Area, Location, <<Suffix>>] when Area =/= <<>>, Location =/= <<>>, Suffix >= $a, Suffix =< $z ->
            [{?CLOUD_AVAILABILITY_ZONE, Zone}, {?CLOUD_REGION, <<Area/binary, "-", Location/binary>>}];
        _ ->
            []
    end.
