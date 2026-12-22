A self-signed certificate for `localhost` and its key, for `test/test_tls.ml`.
Nothing trusts it, and it protects nothing.

    openssl req -x509 -newkey ec -pkeyopt ec_paramgen_curve:prime256v1 -nodes \
      -keyout key.pem -out cert.pem -days 36500 -subj /CN=localhost \
      -addext subjectAltName=DNS:localhost
