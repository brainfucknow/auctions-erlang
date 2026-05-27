# syntax=docker/dockerfile:1

# ---------- Build stage ----------
FROM erlang:28 AS builder

WORKDIR /app

# Cache dependencies first
COPY rebar.config rebar.lock ./
RUN rebar3 get-deps

# Copy sources and compile
COPY src/ ./src/
COPY priv/ ./priv/
COPY test/ ./test/
COPY bin/ ./bin/

RUN rebar3 compile

# ---------- Runtime stage ----------
FROM erlang:28

WORKDIR /app

COPY --from=builder /app/_build /app/_build
COPY --from=builder /app/rebar.config /app/rebar.config
COPY --from=builder /app/rebar.lock /app/rebar.lock
COPY --from=builder /app/src /app/src
COPY --from=builder /app/priv /app/priv
COPY --from=builder /app/bin /app/bin

RUN chmod +x /app/bin/start_server

EXPOSE 8080

CMD ["sh", "-c", "exec erl -pa _build/default/lib/*/ebin -noinput -eval 'application:ensure_all_started(auctions).'"]
