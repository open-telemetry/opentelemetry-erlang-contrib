defmodule OpentelemetryGrpc.SemConv do
  @moduledoc false

  # the RPC conventions went stable in v1.45.0, and existing instrumentations
  # keep emitting the experimental v1.37.0 ones unless OTEL_SEMCONV_STABILITY_OPT_IN asks
  # https://github.com/open-telemetry/semantic-conventions/blob/main/docs/non-normative/rpc-migration.md

  alias OpenTelemetry.SemConv.Incubating.RPCAttributes
  alias OpenTelemetry.SemConv.NetworkAttributes
  alias OpentelemetryGrpc.StatusCode

  @type stability :: :experimental | :stable | :dup

  @spec stability() :: stability()
  def stability do
    opt_ins =
      "OTEL_SEMCONV_STABILITY_OPT_IN"
      |> System.get_env("")
      |> String.split(",", trim: true)
      |> Enum.map(&String.trim/1)

    to_stability("rpc/dup" in opt_ins, "rpc" in opt_ins)
  end

  # setup/1 puts the stability in the handler config; a handler attached without
  # it keeps the experimental conventions instead of raising, since raising
  # would detach it
  @spec from_config(term()) :: stability()
  def from_config(%{stability: stability}), do: stability
  def from_config(_config), do: :experimental

  # rpc/dup takes precedence over rpc
  defp to_stability(true, _rpc), do: :dup
  defp to_stability(false, true), do: :stable
  defp to_stability(false, false), do: :experimental

  @spec rpc_attributes(stability(), String.t(), String.t()) :: map()
  def rpc_attributes(:experimental, service, method) do
    %{
      RPCAttributes.rpc_system() => RPCAttributes.rpc_system_values().grpc,
      RPCAttributes.rpc_service() => service,
      RPCAttributes.rpc_method() => method,
      NetworkAttributes.network_transport() => "tcp"
    }
  end

  # opentelemetry_semantic_conventions does not ship the stable RPC keys yet
  def rpc_attributes(:stable, service, method) do
    %{
      :"rpc.system.name" => "grpc",
      RPCAttributes.rpc_method() => "#{service}/#{method}"
    }
  end

  # both conventions name the method rpc.method, so the stable value wins
  def rpc_attributes(:dup, service, method) do
    Map.merge(
      rpc_attributes(:experimental, service, method),
      rpc_attributes(:stable, service, method)
    )
  end

  @spec status_code_attributes(stability(), term()) :: map()
  def status_code_attributes(:experimental, status_code) do
    %{RPCAttributes.rpc_grpc_status_code() => status_code}
  end

  # the conventions name a status code by its gRPC name, and fall back to the
  # number when gRPC defines no name for it
  def status_code_attributes(:stable, status_code) do
    %{:"rpc.status_code" => stable_status_code(status_code)}
  end

  def status_code_attributes(:dup, status_code) do
    Map.merge(
      status_code_attributes(:experimental, status_code),
      status_code_attributes(:stable, status_code)
    )
  end

  # the stable conventions require a status code on every gRPC client span, so a
  # call that failed before one came back records UNKNOWN, the status gRPC uses
  # for errors that carry none; the experimental conventions never recorded a
  # status code the server did not send, so they stay as they were
  @spec missing_status_code_attributes(stability()) :: map()
  def missing_status_code_attributes(:experimental), do: %{}

  def missing_status_code_attributes(_stability) do
    status_code_attributes(:stable, GRPC.Status.unknown())
  end

  # a status that is not a number cannot be named or spelled out, and raising
  # here would detach the telemetry handler
  defp stable_status_code(status_code) when is_integer(status_code) do
    case StatusCode.name(status_code) do
      "_OTHER" -> Integer.to_string(status_code)
      name -> name
    end
  end

  defp stable_status_code(_status_code), do: "_OTHER"
end
