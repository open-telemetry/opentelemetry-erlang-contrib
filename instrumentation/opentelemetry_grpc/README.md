# OpentelemetryGrpc

[![EEF Observability WG project](https://img.shields.io/badge/EEF-Observability-black)](https://github.com/erlef/eef-observability-wg)
[![Hex.pm](https://img.shields.io/hexpm/v/opentelemetry_grpc)](https://hex.pm/packages/opentelemetry_grpc)

OpenTelemetry instrumentation for gRPC clients and servers in Elixir, enabling distributed tracing, error tracking, and context propagation across services.

This library provides comprehensive tracing for gRPC applications, supporting both client and server instrumentation with proper context propagation according to OpenTelemetry semantic conventions.

## Features

- **Client Instrumentation**: Automatic tracing of outgoing gRPC requests
- **Server Instrumentation**: Automatic tracing of incoming gRPC requests  
- **Context Propagation**: Proper trace context propagation between services
- **Error Handling**: Comprehensive error tracking and status reporting using gRPC status codes
- **Semantic Conventions**: Follows OpenTelemetry semantic conventions for RPC

## Installation

Add `opentelemetry_grpc` to your list of dependencies in `mix.exs`:

```elixir
def deps do
  [
    {:opentelemetry_grpc, "~> 1.0"}
  ]
end
```

## Usage

### Basic Setup

For most applications, you can set up both client and server instrumentation:

```elixir
# In your application startup (e.g., Application.start/2)
OpentelemetryGrpc.setup()
```

### Client Instrumentation

To instrument only gRPC client calls:

```elixir
OpentelemetryGrpc.Client.setup()
```

For context propagation in client requests, add the interceptor to your gRPC channel. The OpenTelemetry interceptor should typically be the first in the list to ensure proper context propagation:

```elixir
{:ok, channel} = GRPC.Stub.connect("localhost:50051",
  interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor])

# Use the channel for your gRPC calls
MyService.Stub.my_method(channel, request)
```

A client span for a server streaming call ends when the stream opens, because that is when gRPC reports the call as finished. It carries no status code and no span status, since the final status only arrives in the trailers while the stream is consumed.

### Server Instrumentation

To instrument only gRPC server requests:

```elixir
OpentelemetryGrpc.Server.setup()
```

By default, server instrumentation includes context propagation from incoming request headers. To control span relationships:

```elixir
# Create child spans (default) - spans should be part of the same trace
OpentelemetryGrpc.Server.setup(span_relationship: :child)

# Create span links instead of parent-child relationships - use for fire-and-forget or detached async processing
OpentelemetryGrpc.Server.setup(span_relationship: :link)

# Disable context propagation entirely - useful for isolated traces
OpentelemetryGrpc.Server.setup(span_relationship: :none)
```

### Advanced Configuration

You can pass server-specific options through the main setup function:

```elixir
OpentelemetryGrpc.setup(server: [span_relationship: :link])
```

### Semantic Conventions Stability

The RPC semantic conventions are stable as of [v1.45.0](https://github.com/open-telemetry/semantic-conventions/blob/v1.45.0/docs/rpc/grpc.md), but the spans keep the experimental [v1.37.0](https://github.com/open-telemetry/semantic-conventions/blob/v1.37.0/docs/rpc/grpc.md) attributes by default so existing dashboards and alerts keep working. To migrate, set `OTEL_SEMCONV_STABILITY_OPT_IN` to a comma-separated list before calling `setup/1`. The value is read once, when the handlers are attached.

- `rpc` emits the stable RPC attributes in place of the experimental ones.
- `rpc/dup` emits both, so old and new queries can run side by side. It takes precedence over `rpc`.

Attributes outside the RPC conventions, such as `network.protocol.name`, `network.protocol.version`, `server.address`, `server.port`, `error.type`, `elixir.grpc.server_module` and `elixir.grpc.endpoint_module`, are emitted the same way in every mode.

The stable conventions change these attributes:

| Experimental (default) | Stable (`rpc`) |
| --- | --- |
| `rpc.system` (`grpc`) | `rpc.system.name` (`"grpc"`) |
| `rpc.service` (`my.pkg.Greeter`) | Removed, the service is part of `rpc.method` |
| `rpc.method` (`SayHello`) | `rpc.method` (`my.pkg.Greeter/SayHello`) |
| `rpc.grpc.status_code`, an integer (`0`) | `rpc.status_code`, a string (`"OK"`) |
| `network.transport` (`tcp`) | Removed |

With `rpc` or `rpc/dup`, a client call that fails before the server sends a status code records `rpc.status_code` as `"UNKNOWN"`, because the stable conventions require it on every client span. A status code gRPC has no name for is recorded as its number, such as `"100"`.

Both conventions use the `rpc.method` key, so with `rpc/dup` it carries the stable `Service/Method` value and the bare method name is no longer emitted. Before enabling `rpc/dup`, move any query that filters on `rpc.method` with a bare method name, such as `rpc.service = "my.pkg.Greeter" AND rpc.method = "SayHello"`, to the fully qualified value.

`error.type` is set only when a call fails, to one of:

- the gRPC status code name, such as `UNAVAILABLE`, when a status code came back,
- the exception module, such as `ArgumentError`, when a client call failed with an exception before a status code came back,
- `_OTHER` otherwise, for example for a throw, an exit or a status code gRPC has no name for.

## Context Propagation

The library supports OpenTelemetry context propagation:

- **Client**: Use `OpentelemetryGrpc.ContextPropagatorInterceptor` to inject trace context into outgoing requests
- **Server**: Context is automatically extracted from incoming request headers (when enabled)
