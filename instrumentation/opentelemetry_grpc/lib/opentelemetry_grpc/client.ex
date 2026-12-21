defmodule OpentelemetryGrpc.Client do
  @moduledoc """
  OpenTelemetry handler for gRPC client telemetry events.

  Attaches telemetry handlers for gRPC client events, automatically creating
  OpenTelemetry spans for outgoing RPC calls following OpenTelemetry semantic
  conventions.
  """

  alias OpenTelemetry.SemConv.NetworkAttributes
  alias OpenTelemetry.SemConv.ServerAttributes
  alias OpenTelemetry.SemConv.ErrorAttributes

  alias OpenTelemetry.Tracer
  alias OpentelemetryGrpc.SemConv
  alias OpentelemetryGrpc.StatusCode

  @grpc_client_tracer_id OpentelemetryGrpc.Client

  @client_events [
    [:grpc, :client, :rpc, :start],
    [:grpc, :client, :rpc, :stop],
    [:grpc, :client, :rpc, :exception]
  ]

  @status_code_ok GRPC.Status.ok()
  @network_transport NetworkAttributes.network_transport()

  @doc """
  Set up telemetry handlers for gRPC client events.

  The `OTEL_SEMCONV_STABILITY_OPT_IN` environment variable picks the semantic
  conventions the spans follow, and is read once, when this function runs. See
  the "Semantic Conventions Stability" section of the README.

  ## Examples

      # Basic setup
      OpentelemetryGrpc.Client.setup()

  """
  @spec setup(keyword()) :: :ok
  def setup(opts \\ []) do
    config =
      opts
      |> Enum.into(%{})
      |> Map.put(:stability, SemConv.stability())

    :telemetry.attach_many(
      {__MODULE__, :grpc_client_handler},
      @client_events,
      &__MODULE__.handle_event/4,
      config
    )
  end

  @doc false
  def handle_event([:grpc, :client, :rpc, :start], _measurements, metadata, config) do
    span_name = "#{metadata.stream.service_name}/#{metadata.stream.method_name}"

    attributes =
      SemConv.from_config(config)
      |> SemConv.rpc_attributes(metadata.stream.service_name, metadata.stream.method_name)
      |> Map.merge(%{
        NetworkAttributes.network_protocol_name() => "http",
        NetworkAttributes.network_protocol_version() => "2"
      })
      |> maybe_add_server_address(metadata.stream)
      |> maybe_add_server_port(metadata.stream)
      |> maybe_set_unix_transport(metadata.stream)

    OpentelemetryTelemetry.start_telemetry_span(@grpc_client_tracer_id, span_name, metadata, %{
      kind: :client,
      attributes: attributes
    })
  end

  @doc false
  def handle_event([:grpc, :client, :rpc, :stop], _measurements, metadata, config) do
    OpentelemetryTelemetry.set_current_telemetry_span(@grpc_client_tracer_id, metadata)

    record_client_stop_result(metadata.result, metadata.stream, SemConv.from_config(config))

    OpentelemetryTelemetry.end_telemetry_span(@grpc_client_tracer_id, metadata)
  end

  @doc false
  def handle_event([:grpc, :client, :rpc, :exception], _measurements, metadata, config) do
    span_ctx = OpentelemetryTelemetry.set_current_telemetry_span(@grpc_client_tracer_id, metadata)
    record_client_exception(span_ctx, metadata, SemConv.from_config(config))
    OpentelemetryTelemetry.end_telemetry_span(@grpc_client_tracer_id, metadata)
  end

  # the call returns as soon as the stream opens, so the final status code is
  # still unknown and only arrives in the trailers while the caller enumerates
  defp record_client_stop_result(result, %{server_stream: true}, _stability)
       when is_tuple(result) and elem(result, 0) == :ok,
       do: :ok

  defp record_client_stop_result(result, _stream, stability) do
    record_client_span_result(result, stability)
  end

  # a raised RPCError carries the status code, which names the error like a returned one
  defp record_client_exception(
         span_ctx,
         %{reason: %GRPC.RPCError{} = error} = metadata,
         stability
       ) do
    OpenTelemetry.Span.record_exception(span_ctx, error, metadata.stacktrace)
    record_client_span_result({:error, error}, stability)
  end

  # the call failed before a status code came back, so the exception names the
  # error; an error that is not an exception, like :badarith, is normalized first
  defp record_client_exception(span_ctx, %{kind: :error} = metadata, stability) do
    exception = Exception.normalize(:error, metadata.reason, metadata.stacktrace)
    OpenTelemetry.Span.record_exception(span_ctx, exception, metadata.stacktrace)
    record_client_span_result({:error, exception}, stability)
  end

  # throw and exit carry no exception to record or name the error by, and the
  # thrown or exited term is arbitrary, so it does not describe the error either
  defp record_client_exception(span_ctx, _metadata, stability) do
    OpenTelemetry.Span.set_attributes(span_ctx, SemConv.missing_status_code_attributes(stability))
    OpenTelemetry.Span.set_attributes(span_ctx, %{ErrorAttributes.error_type() => "_OTHER"})
    OpenTelemetry.Span.set_status(span_ctx, OpenTelemetry.status(:error))
  end

  defp record_client_span_result({:ok, response, _metadata}, stability) do
    # The 3-tuple format returned when return_headers: true option is used.
    record_client_span_result({:ok, response}, stability)
  end

  defp record_client_span_result({:ok, _response}, stability) do
    Tracer.set_attributes(SemConv.status_code_attributes(stability, @status_code_ok))
  end

  defp record_client_span_result(
         {:error, %GRPC.RPCError{status: status, message: message}},
         stability
       ) do
    Tracer.set_attributes(SemConv.status_code_attributes(stability, status))
    Tracer.set_attributes(%{ErrorAttributes.error_type() => StatusCode.name(status)})

    status_name = StatusCode.name(status)
    Tracer.set_status(OpenTelemetry.status(:error, message || "gRPC error: #{status_name}"))
  end

  # no status code came back, so the exception names and describes the error
  defp record_client_span_result({:error, %error_struct{} = error}, stability)
       when is_exception(error) do
    Tracer.set_attributes(SemConv.missing_status_code_attributes(stability))
    Tracer.set_attributes(%{ErrorAttributes.error_type() => inspect(error_struct)})
    Tracer.set_status(OpenTelemetry.status(:error, Exception.message(error)))
  end

  # no status code came back and no exception names or describes the error
  defp record_client_span_result({:error, error}, stability) do
    Tracer.set_attributes(SemConv.missing_status_code_attributes(stability))
    Tracer.set_attributes(%{ErrorAttributes.error_type() => "_OTHER"})
    Tracer.set_status(:error, inspect(error))
  end

  defp record_client_span_result(_result, _stability), do: :ok

  defp maybe_add_server_address(attrs, %{channel: %{host: host}})
       when is_binary(host) and host != "unknown" do
    Map.put(attrs, ServerAttributes.server_address(), host)
  end

  # unix socket channels carry the socket path as the host
  defp maybe_add_server_address(attrs, %{channel: %{host: {:local, path}}})
       when is_binary(path) do
    Map.put(attrs, ServerAttributes.server_address(), path)
  end

  defp maybe_add_server_address(attrs, _), do: attrs

  defp maybe_add_server_port(attrs, %{channel: %{port: port}})
       when is_integer(port) and port > 0 do
    Map.put(attrs, ServerAttributes.server_port(), port)
  end

  defp maybe_add_server_port(attrs, _), do: attrs

  # only override a transport the conventions set, since the stable ones have none
  defp maybe_set_unix_transport(
         %{@network_transport => _} = attrs,
         %{channel: %{host: {:local, _path}}}
       ) do
    %{attrs | @network_transport => "unix"}
  end

  defp maybe_set_unix_transport(attrs, _), do: attrs
end
