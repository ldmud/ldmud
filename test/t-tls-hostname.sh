#! /bin/sh

if ! ${DRIVER} --options | grep -q 'TLS supported'; then
    echo "Skipping TLS hostname test: TLS not supported." >&2
    exit 0
fi

if ! command -v openssl > /dev/null; then
    echo "Skipping TLS hostname test: openssl not found." >&2
    exit 0
fi

# Create a throwaway key and self-signed certificate.
KEY="${TEST_LOGFILE}.key"
CERT="${TEST_LOGFILE}.cert"
trap 'rm -f "${KEY}" "${CERT}"' EXIT

openssl req -x509 -newkey rsa:2048 -nodes -days 2 -subj "/CN=LDMud test" \
    -addext "subjectAltName=DNS:mud.example,DNS:*.wild.example,IP:127.0.0.1" \
    -keyout "${KEY}" -out "${CERT}" 2> "${TEST_OUTPUTFILE}" \
|| { cat "${TEST_OUTPUTFILE}" >&2; exit 1; }

# The paths are relative to the mudlib directory.
${DRIVER} ${DRIVER_DEFAULTS} -Mmaster -mtls-hostname ${PORT} \
    --tls-key ".${KEY}" --tls-cert ".${CERT}" --tls-trustfile ".${CERT}" \
    --debug-file ".${TEST_LOGFILE}" > "${TEST_OUTPUTFILE}"
