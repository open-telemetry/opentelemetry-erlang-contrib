# Google Compute Engine resource detector

Add `opentelemetry_resource_detector_gcp` to your application dependencies.
Include the detector in the OpenTelemetry SDK's `resource_detectors` list in
`sys.config`, preserving any other detectors your application uses:

```erlang
[{opentelemetry, [
    {resource_detectors, [otel_resource_env_var, otel_resource_app_env,
                          otel_resource_detector_gcp]}
]}].
```

The detector reads the VM's machine type, ID, name, hostname, zone and project
ID from the [Compute Engine metadata server](https://cloud.google.com/compute/docs/metadata/predefined-metadata-keys).
It reports the project ID as `cloud.account.id` and derives the region from the
zone. It returns an empty resource when Compute Engine metadata is unavailable
and omits individual attributes when their metadata is missing.

Run `rebar3 eunit` in this directory. Tests use a loopback metadata server.
