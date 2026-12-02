"Tests related to PostgREST connection and connections pools"

import os
import re
import shutil
import subprocess
import uuid
import resource as unix
import signal
import time
import pytest

from config import SECRET
from util import (
    Thread,
    jwtauthheader,
    FaultProxy,
    drain_stdout,
    psql_as_superuser,
)
from postgrest import (
    Admin,
    run,
    run_pgproxy,
    wait_until_exit,
)


def test_fail_with_invalid_password(defaultenv):
    "Connecting with an invalid password should fail without retries."
    uri = f'postgresql://?dbname={defaultenv["PGDATABASE"]}&host={defaultenv["PGHOST"]}&user=some_protected_user&password=invalid_pass'
    env = {**defaultenv, "PGRST_DB_URI": uri}
    with run(env=env, wait_for=None) as postgrest:
        exitCode = wait_until_exit(postgrest)
        assert exitCode == 1


def test_connect_with_dburi(dburi, defaultenv):
    "Connecting with db-uri instead of LIPQ* environment variables should work."
    defaultenv_without_libpq = {
        key: value
        for key, value in defaultenv.items()
        if key not in ["PGDATABASE", "PGHOST", "PGUSER"]
    }
    env = {**defaultenv_without_libpq, "PGRST_DB_URI": dburi.decode()}
    with run(env=env):
        pass


@pytest.mark.parametrize("dburi_type", ["no_params", "no_params_qmark", "with_params"])
def test_get_pgrst_version_with_uri_connection_string(dburi_type, dburi, defaultenv):
    "The fallback_application_name should be added to the db-uri if it has a URI format"
    defaultenv_without_libpq = {
        key: value
        for key, value in defaultenv.items()
        if key not in ["PGDATABASE", "PGHOST", "PGUSER"]
    }

    env = {
        "no_params": {**defaultenv, "PGRST_DB_URI": "postgresql://"},
        "no_params_qmark": {**defaultenv, "PGRST_DB_URI": "postgresql://?"},
        "with_params": {**defaultenv_without_libpq, "PGRST_DB_URI": dburi.decode()},
    }

    with run(env=env[dburi_type]) as postgrest:
        response = postgrest.session.post("/rpc/get_pgrst_version")
        version = '"%s"' % response.headers["Server"].replace(
            "postgrest/", "PostgREST "
        )
        assert response.text == version


def test_get_pgrst_version_with_keyval_connection_string(defaultenv):
    "The fallback_application_name should be added to the db-uri if it has a keyword/value format"
    uri = f'dbname={defaultenv["PGDATABASE"]} host={defaultenv["PGHOST"]} user={defaultenv["PGUSER"]}'
    defaultenv_without_libpq = {
        key: value
        for key, value in defaultenv.items()
        if key not in ["PGDATABASE", "PGHOST", "PGUSER"]
    }
    env = {**defaultenv_without_libpq, "PGRST_DB_URI": uri}

    with run(env=env) as postgrest:
        response = postgrest.session.post("/rpc/get_pgrst_version")
        version = '"%s"' % response.headers["Server"].replace(
            "postgrest/", "PostgREST "
        )
        assert response.text == version


def test_fail_with_invalid_dbname_and_automatic_recovery_disabled(defaultenv):
    "Should fail without retries when automatic recovery is disabled and dbname is invalid"
    dbname = "INVALID"
    uri = f'postgresql://?dbname={dbname}&host={defaultenv["PGHOST"]}&user={defaultenv["PGUSER"]}'
    env = {
        **defaultenv,
        "PGRST_DB_URI": uri,
        "PGRST_DB_POOL_AUTOMATIC_RECOVERY": "false",
    }

    with run(env=env, wait_for=None) as postgrest:
        exitCode = wait_until_exit(postgrest)
        assert exitCode == 1


def test_fail_with_automatic_recovery_disabled_and_terminated_using_query(defaultenv):
    "Should fail without retries when automatic recovery is disabled and pg_terminate_backend(pid) is called"

    env = {
        **defaultenv,
        "PGRST_DB_POOL_AUTOMATIC_RECOVERY": "false",
        "PGAPPNAME": "target",
    }

    app_name = "'{}'".format(env["PGAPPNAME"])

    with run(env=env) as postgrest:
        os.system(
            f'psql -d {env["PGDATABASE"]} -U {env["PGUSER"]} -h {env["PGHOST"]} --set ON_ERROR_STOP=1 -a -c "SELECT terminate_pgrst({app_name})"'
        )

        exitCode = wait_until_exit(postgrest)
        assert exitCode == 1


def test_read_dburi_from_stdin_without_eol(dburi, defaultenv):
    "Reading the dburi from stdin with a single line should work."
    defaultenv_without_libpq = {
        key: value
        for key, value in defaultenv.items()
        if key not in ["PGDATABASE", "PGHOST", "PGUSER"]
    }
    env = {**defaultenv_without_libpq, "PGRST_DB_URI": "@/dev/stdin"}

    with run(env=env, stdin=dburi):
        pass


def test_read_dburi_from_stdin_with_eol(dburi, defaultenv):
    "Reading the dburi from stdin containing a newline should work."
    defaultenv_without_libpq = {
        key: value
        for key, value in defaultenv.items()
        if key not in ["PGDATABASE", "PGHOST", "PGUSER"]
    }
    env = {**defaultenv_without_libpq, "PGRST_DB_URI": "@/dev/stdin"}

    with run(env=env, stdin=dburi + b"\n"):
        pass


def test_flush_pool_no_interrupt(defaultenv):
    "Flushing the pool via SIGUSR1 doesn't interrupt ongoing requests"

    with run(env=defaultenv) as postgrest:

        def sleep():
            response = postgrest.session.get("/rpc/sleep?seconds=0.5")
            assert response.text == ""
            assert response.status_code == 204

        t = Thread(target=sleep)
        t.start()

        # make sure the request has started
        time.sleep(0.1)

        # SIGUSR1 causes the postgres connection pool to be flushed
        postgrest.process.send_signal(signal.SIGUSR1)

        t.join()


def test_no_pool_connection_required_on_bad_http_logic(defaultenv):
    "no pool connection should be consumed for failing on invalid http logic"

    with run(env=defaultenv, no_pool_connection_available=True) as postgrest:
        # not found nested route shouldn't require opening a connection
        response = postgrest.session.head("/path/notfound")
        assert response.status_code == 404

        # an invalid http method on a resource shouldn't require opening a connection
        response = postgrest.session.request("TRACE", "/projects")
        assert response.status_code == 405
        response = postgrest.session.patch("/rpc/hello")
        assert response.status_code == 405


def test_no_pool_connection_required_on_options(defaultenv):
    "no pool connection should be consumed for OPTIONS requests"

    with run(env=defaultenv, no_pool_connection_available=True) as postgrest:
        # OPTIONS on a table shouldn't require opening a connection
        response = postgrest.session.options("/projects")
        assert response.status_code == 200

        # OPTIONS on RPC shouldn't require opening a connection
        response = postgrest.session.options("/rpc/hello")
        assert response.status_code == 200

        # OPTIONS on root shouldn't require opening a connection
        response = postgrest.session.options("/")
        assert response.status_code == 200


def test_no_pool_connection_required_on_bad_jwt_claim(defaultenv):
    "no pool connection should be consumed for failing on invalid jwt"

    env = {**defaultenv, "PGRST_JWT_SECRET": SECRET}

    with run(env=env, no_pool_connection_available=True) as postgrest:
        # A JWT with an invalid signature shouldn't open a connection
        wrong_secret = "This is the most wrong secret of all secrets"
        headers = jwtauthheader({"role": "postgrest_test_author"}, wrong_secret)
        response = postgrest.session.get("/projects", headers=headers)
        assert response.status_code == 401


def test_no_pool_connection_required_on_bad_embedding(defaultenv):
    "no pool connection should be consumed for failing to embed"

    with run(env=defaultenv, no_pool_connection_available=True) as postgrest:
        # OPTIONS on a table shouldn't require opening a connection
        response = postgrest.session.get("/projects?select=*,unexistent(*)")
        assert response.status_code == 400


@pytest.mark.parametrize("level", ["crit", "error", "warn", "info", "debug"])
def test_pool_acquisition_timeout(level, defaultenv):
    "Verify that PGRST_DB_POOL_ACQUISITION_TIMEOUT times out when the pool is empty"

    env = {
        **defaultenv,
        "PGRST_DB_POOL": "1",
        "PGRST_DB_POOL_ACQUISITION_TIMEOUT": "1",  # 1 second
        "PGRST_LOG_LEVEL": level,
    }

    with run(
        env=env, no_pool_connection_available=True, wait_max_seconds=3
    ) as postgrest:
        response = postgrest.session.get("/projects")
        assert response.status_code == 504
        data = response.json()
        assert data["message"] == "Timed out acquiring connection from connection pool."

        # ensure the message appears on the logs as well
        output = sorted(postgrest.read_stdout(nlines=10))

        if level == "crit":
            assert len(output) == 0
        else:
            assert any(" 504 " in line for line in output)
            assert any(
                "Timed out acquiring connection from connection pool." in line
                for line in output
            )


def test_pool_acquisition_timeout_logs_are_debounced(defaultenv):
    "Pool acquisition timeout diagnostic logs should be debounced over a burst of failures"

    env = {
        **defaultenv,
        "PGRST_DB_POOL": "1",
        "PGRST_DB_POOL_ACQUISITION_TIMEOUT": "1",
        "PGRST_LOG_LEVEL": "error",
    }
    total_requests = 6

    with run(
        env=env, no_pool_connection_available=True, wait_max_seconds=3
    ) as postgrest:

        def request_timeout():
            response = postgrest.session.get("/projects")
            assert response.status_code == 504
            assert (
                response.json()["message"]
                == "Timed out acquiring connection from connection pool."
            )
            return response

        request_timeout()

        threads = [Thread(target=request_timeout) for _ in range(total_requests - 1)]
        for thread in threads:
            thread.start()
        for thread in threads:
            thread.join()

        # Logger debouncing logs the first timeout immediately and, if more
        # timeouts happen during the cooldown, logs one more time afterwards.
        time.sleep(6)
        output = drain_stdout(postgrest)

    access_logs = [line for line in output if ' "GET /projects HTTP/1.1" 504 ' in line]
    timeout_logs = [
        line
        for line in output
        if "Timed out acquiring connection from connection pool." in line
    ]

    assert len(access_logs) == total_requests
    assert len(timeout_logs) == 2


def assert_connection_lost(response):
    "A lost connection is a 503 PGRST001 with a message and a retry hint, never an empty 400"
    assert response.status_code == 503, response.text
    assert "Retry-After" in response.headers
    body = response.json()
    assert body["code"] == "PGRST001"
    assert body["message"] != ""


def test_connection_closed_silently_during_a_request_is_a_503(defaultenv):
    "A connection closed without an error message while a request runs is a 503 PGRST001, not a 400 with an empty error"

    # The proxy closes the connection after one idle second, without telling
    # anyone why: libpq makes up a failed result with no SQLSTATE.
    # Without the listener, only the pool connects to the database.
    with run_pgproxy(defaultenv, proxy_timeout="1s") as pgproxyhost:
        env = {
            **defaultenv,
            "PGHOST": pgproxyhost,
            "PGRST_DB_CHANNEL_ENABLED": "false",
        }

        with run(env=env) as postgrest:
            assert_connection_lost(postgrest.session.get("/rpc/sleep?seconds=3"))

            # the broken connection is not reused
            assert postgrest.session.get("/projects").status_code == 200

            metrics = postgrest.admin.get("/metrics").text
            assert "pgrst_db_connections_lost_total 1" in metrics or "pgrst_db_connections_lost_total 2" in metrics


def test_connection_terminated_during_a_request_is_a_503(defaultenv):
    "A backend terminated while a request runs is a 503 PGRST001 and the next request works"

    env = {**defaultenv, "PGRST_DB_CHANNEL_ENABLED": "false"}

    with run(env=env) as postgrest:
        results = []
        request = Thread(
            target=lambda: results.append(postgrest.session.get("/rpc/sleep?seconds=3"))
        )
        request.start()
        time.sleep(0.5)
        psql_as_superuser(
            "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE application_name LIKE 'PostgREST%' AND state = 'active'"
        )
        request.join()

        assert_connection_lost(results[0])
        assert postgrest.session.get("/projects").status_code == 200


def test_idle_pool_connections_of_a_lost_database_fail_at_most_one_request(defaultenv):
    "When the database closed all the pool connections, one failed request replaces them all instead of one request per connection"

    env = {**defaultenv, "PGRST_DB_POOL": "4", "PGRST_DB_CHANNEL_ENABLED": "false"}

    with run(env=env) as postgrest:
        # fill the pool with idle connections
        threads = [
            Thread(target=lambda: postgrest.session.get("/rpc/sleep?seconds=0.3"))
            for _ in range(4)
        ]
        for t in threads:
            t.start()
        for t in threads:
            t.join()

        # returns once the backends exited, so the connections are closed before the requests
        psql_as_superuser(
            "SELECT pg_terminate_backend(pid, 10000) FROM pg_stat_activity WHERE application_name LIKE 'PostgREST%'"
        )

        responses = [postgrest.session.get("/projects") for _ in range(8)]
        failed = [r for r in responses if r.status_code != 200]
        assert len(failed) <= 1
        for response in failed:
            assert_connection_lost(response)


def test_a_client_error_is_still_a_400_after_the_connection_was_lost(defaultenv):
    "An invalid request stays a 400 with its own error, so only a lost connection is a 503"

    with run_pgproxy(defaultenv, proxy_timeout="1s") as pgproxyhost:
        env = {
            **defaultenv,
            "PGHOST": pgproxyhost,
            "PGRST_DB_CHANNEL_ENABLED": "false",
        }

        with run(env=env, wait_for=Admin.live) as postgrest:
            assert_connection_lost(postgrest.session.get("/rpc/sleep?seconds=3"))

            response = postgrest.session.post(
                "/projects",
                data="{not json",
                headers={"Content-Type": "application/json"},
            )
            assert response.status_code == 400
            assert response.json()["code"] != ""


def selfsigned_cert(tmp_path):
    "A throwaway certificate for the TLS cases, or skip when openssl is missing"
    if shutil.which("openssl") is None:
        pytest.skip("openssl is needed to make a certificate")
    cert, key = tmp_path / "cert.pem", tmp_path / "key.pem"
    subprocess.run(
        ["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
         "-subj", "/CN=localhost", "-keyout", str(key), "-out", str(cert)],
        check=True, capture_output=True,
    )
    return str(cert), str(key)


def cats_with_name(name):
    return psql_as_superuser(
        f"SELECT count(*) FROM cats WHERE name = '{name}'", capture_output=True
    ).strip()


@pytest.mark.parametrize("pipeline", ["true", "false"], ids=["pipelined", "sequential"])
@pytest.mark.parametrize("how", ["fin", "rst"])
@pytest.mark.parametrize("applied", [True, False], ids=["server-got-commit", "server-never-got-commit"])
def test_connection_lost_at_commit_says_the_outcome_is_unknown(defaultenv, how, applied, pipeline):
    "A write that loses its connection at COMMIT is a 503 PGRST001 with a hint that the outcome is unknown"

    name = f"commit-{how}-{applied}-{pipeline}-{uuid.uuid4()}"
    with FaultProxy(defaultenv["PGHOST"], b"COMMIT\x00", how=how, cut_after_forward=applied) as proxy:
        env = {
            **defaultenv,
            "PGHOST": "127.0.0.1",
            "PGPORT": str(proxy.port),
            "PGRST_DB_CHANNEL_ENABLED": "false",
            # with prepared statements the statement text goes only the first time, COMMIT is then a name
            "PGRST_DB_PREPARED_STATEMENTS": "false",
            "PGRST_DB_PIPELINE_MODE": pipeline,
        }
        with run(env=env) as postgrest:
            proxy.arm()
            response = postgrest.session.post(
                "/cats", json={"id": str(uuid.uuid4()), "name": name}
            )
            assert_connection_lost(response)
            assert "outcome of the transaction is unknown" in (response.json()["hint"] or ""), response.text
            # the answer is honest: the transaction was applied or not, the client cannot tell
            assert cats_with_name(name) == ("1" if applied else "0")
            assert proxy.cuts == 1


def test_connection_lost_before_commit_has_no_unknown_outcome_hint(defaultenv):
    "A write that loses its connection before COMMIT never committed, so it carries no unknown-outcome hint"

    name = f"before-{uuid.uuid4()}"
    with FaultProxy(defaultenv["PGHOST"], b"INSERT INTO", how="fin", cut_after_forward=False) as proxy:
        env = {
            **defaultenv,
            "PGHOST": "127.0.0.1",
            "PGPORT": str(proxy.port),
            "PGRST_DB_CHANNEL_ENABLED": "false",
            # with prepared statements the statement text goes only the first time, COMMIT is then a name
            "PGRST_DB_PREPARED_STATEMENTS": "false",
            # in pipeline mode the INSERT and COMMIT are one batch, whose outcome is unknown too
            "PGRST_DB_PIPELINE_MODE": "false",
        }
        with run(env=env) as postgrest:
            proxy.arm()
            response = postgrest.session.post(
                "/cats", json={"id": str(uuid.uuid4()), "name": name}
            )
            assert_connection_lost(response)
            assert response.json()["hint"] is None
            assert cats_with_name(name) == "0"


@pytest.mark.parametrize("how", ["rst", "tls-eof", "tls-close-notify"])
def test_connection_lost_under_tls_or_reset_is_a_503(defaultenv, tmp_path, how):
    "A TCP reset, and a TLS connection closed with or without close_notify, mid-request are a 503 PGRST001"

    tls = selfsigned_cert(tmp_path) if how.startswith("tls") else None
    with FaultProxy(defaultenv["PGHOST"], b"sleep", how=how, cut_after_forward=True, tls=tls) as proxy:
        env = {
            **defaultenv,
            "PGHOST": "127.0.0.1",
            "PGPORT": str(proxy.port),
            "PGSSLMODE": "require" if tls else "disable",
            "PGRST_DB_CHANNEL_ENABLED": "false",
        }
        with run(env=env) as postgrest:
            proxy.arm()
            assert_connection_lost(postgrest.session.get("/rpc/sleep?seconds=3"))
            assert postgrest.session.get("/projects").status_code == 200


def test_config_and_requests_survive_an_unreachable_database(defaultenv):
    "While the database is unreachable a request is a 503, never a 401: the config read from the database is kept, not replaced by an empty one"

    with FaultProxy(defaultenv["PGHOST"], b"never", how="fin") as proxy:
        env = {
            **defaultenv,
            "PGHOST": "127.0.0.1",
            "PGPORT": str(proxy.port),
            "PGRST_DB_CHANNEL_ENABLED": "false",
        }
        with run(env=env) as postgrest:
            assert postgrest.session.get("/projects").status_code == 200

            proxy.down()
            statuses = []
            for _ in range(10):
                statuses.append(postgrest.session.get("/projects").status_code)
                time.sleep(0.3)
            # the schema cache reload retries and re-reads the config meanwhile
            assert 401 not in statuses, statuses
            assert set(statuses) <= {503}, statuses

            proxy.up()
            deadline = time.time() + 15
            while time.time() < deadline:
                status = postgrest.session.get("/projects").status_code
                assert status in (200, 503), status
                if status == 200:
                    break
                time.sleep(0.3)
            assert status == 200


def test_a_config_reload_during_an_outage_is_applied_after_it(defaultenv):
    "A config change made while the database is unreachable is applied once it is back: the failed reload is retried"

    with FaultProxy(defaultenv["PGHOST"], b"never", how="fin") as proxy:
        env = {
            **defaultenv,
            "PGHOST": "127.0.0.1",
            "PGPORT": str(proxy.port),
            "PGRST_DB_CONFIG": "true",
            "PGRST_DB_CHANNEL_ENABLED": "false",
        }
        with run(env=env) as postgrest:
            response = postgrest.session.head("/projects")
            assert response.headers["Content-Range"] == "0-4/*"

            proxy.down()
            try:
                # the change is made on the database itself, which the outage does not touch
                psql_as_superuser("SELECT change_max_rows_config(1)")
                postgrest.process.send_signal(signal.SIGUSR2)  # reload the config now: the database is unreachable
                time.sleep(2)
                proxy.up()

                deadline = time.time() + 30
                while time.time() < deadline:
                    response = postgrest.session.head("/projects")
                    if response.status_code == 200 and response.headers["Content-Range"] == "0-0/*":
                        break
                    time.sleep(0.5)
                assert response.status_code == 200, response.status_code
                assert response.headers["Content-Range"] == "0-0/*"
            finally:
                psql_as_superuser("SELECT reset_max_rows_config()")


def test_positive_pool_metric(defaultenv):
    "When a network failure is caused on the pg connection, pgrst_db_pool_available stays positive"

    with run_pgproxy(defaultenv, proxy_timeout="1ms") as pgproxyhost:
        env = {**defaultenv, "PGHOST": pgproxyhost}

        with run(env=env, wait_for=Admin.live) as postgrest:
            response = postgrest.admin.get("/metrics", timeout=1)
            assert response.status_code == 200

            metrics = float(
                re.search(
                    r"pgrst_db_pool_available (-?\d+(?:\.\d+)?)", response.text
                ).group(1)
            )
            assert metrics >= 0


@pytest.mark.skipif(
    not hasattr(unix, "prlimit"),
    reason="reading the limits of another process needs prlimit",
)
def test_raises_open_files_soft_limit(defaultenv):
    "PostgREST raises its soft limit of open files to the hard limit on startup"

    soft, hard = unix.getrlimit(unix.RLIMIT_NOFILE)
    # PostgREST inherits the limits: lower the soft one, so that there is
    # something to raise (256 is still enough to start PostgREST)
    unix.setrlimit(unix.RLIMIT_NOFILE, (min(soft, 256), hard))
    try:
        with run(env=defaultenv) as postgrest:
            limits = unix.prlimit(postgrest.process.pid, unix.RLIMIT_NOFILE)
            assert limits == (hard, hard)
    finally:
        unix.setrlimit(unix.RLIMIT_NOFILE, (soft, hard))
