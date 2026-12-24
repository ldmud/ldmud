/* Tests the hostname option of tls_init_connection().
 *
 * The driver connects to itself. The server's certificate is
 * created by t-tls-hostname.sh. It is self-signed, also used as the
 * trust file and is valid for mud.example, *.wild.example and 127.0.0.1.
 */

#include "/inc/base.inc"
#include "/inc/deep_eq.inc"
#include "/inc/gc.inc"
#include "/sys/configuration.h"
#include "/sys/driver_info.h"
#include "/sys/input_to.h"

#define MODE_SNI  0  /* The server just looks at the raw ClientHello. */
#define MODE_TLS  1  /* The server does the TLS handshake. */
#define MODE_GC   2  /* No callback, garbage collection while connected. */

struct wrong_options
{
    string hostname;
};

/* Each entry: Hostname (or 0 for a call without options),
 *             is it sent as SNI?, does it match the certificate?
 */
mixed *tests = ({
    ({ 0,                   0, 1 }),
    ({ "mud.example",       1, 1 }),
    ({ "foo.wild.example",  1, 1 }),
    ({ "other.example",     1, 0 }),
    ({ "127.0.0.1",         0, 1 }),
    ({ "127.0.0.2",         0, 0 }),
    ({ "::1",               0, 0 }),
});

/* ---------- Variables in the master ---------- */
int mode, current;

/* ---------- Variables in the clones ---------- */
int is_client;
int client_mode;      /* The mode when the client was started. */
string hello = "";

void fail(string str)
{
    msg("FAILURE: %s\n", str);
    shutdown(1);
}

/* ---------- Test control (master) ---------- */
void start_connection()
{
    object client = clone_object(this_object());
    client->start_client();
}

void next_test()
{
    remove_call_out(#'fail);
    if (++current >= sizeof(tests))
    {
        current = 0;
        if (++mode == MODE_GC)
        {
            msg("Testing without callback and garbage collection.\n");
            call_out(#'fail, 10 * __ALARM_TIME__, "Timeout.");
            call_out(#'start_connection, 0);
            return;
        }
    }

    msg("Testing %s with hostname %Q.\n",
        mode == MODE_SNI ? "SNI" : "certificate check", tests[current][0]);
    call_out(#'fail, 10 * __ALARM_TIME__, "Timeout.");
    call_out(#'start_connection, 0);
}

void run_gc(object client)
{
    start_gc(function void(int error) : object client = client
    {
        if (error)
            shutdown(1);
        else
            client->check_after_gc();
    });
}

int query_mode() { return mode; }
mixed *query_test() { return tests[current]; }

object connect()
{
    return clone_object(this_object());
}

string *epilog(int eflag)
{
    msg("\nRunning test for the hostname option of tls_init_connection():\n"
          "--------------------------------------------------------------\n");
    current = -1;
    call_out(#'next_test, 0);
    return 0;
}

/* ---------- Server ---------- */
void receive_hello(string str)
{
    hello += str;

    /* The whole ClientHello arrives at once, but we're getting it
     * in small pieces. So wait until there is nothing more.
     */
    remove_call_out("check_hello");
    call_out("check_hello", __ALARM_TIME__);
    input_to("receive_hello", INPUT_CHARMODE|INPUT_IGNORE_BANG|INPUT_NOECHO);
}

void check_hello()
{
    mixed *test = __MASTER_OBJECT__->query_test();
    int found = strstr(hello, test[0] || "example") >= 0;

    if (sizeof(hello) < 50)
        fail(sprintf("Received only %d characters.", sizeof(hello)));
    else if (found != test[1])
        fail(sprintf("Hostname was %ssent.", found ? "" : "not "));
    else
        __MASTER_OBJECT__->next_test();
    destruct(this_object());
}

void server_logon()
{
    if (__MASTER_OBJECT__->query_mode() == MODE_SNI)
        input_to("receive_hello", INPUT_CHARMODE|INPUT_IGNORE_BANG|INPUT_NOECHO);
    else
        /* The hostname shall be ignored for incoming connections. */
        tls_init_connection(this_object(),
            (<tls_init_connection_options> hostname: "ignored.example"));
}

/* ---------- Client ---------- */
void check_connection(int result, object ob, varargs mixed *extra)
{
    mixed *test = __MASTER_OBJECT__->query_test();
    mixed *cert;

    if (result < 0)
    {
        /* Expected, when the server just closes the connection. */
        if (client_mode != MODE_SNI)
            fail(sprintf("Handshake failed: %s", tls_error(result) || "?"));
        destruct(this_object());
        return;
    }

    if (ob != this_object() || !deep_eq(extra, ({ "extra", 42 })))
    {
        fail(sprintf("Wrong callback arguments: %Q, %Q", ob, extra));
        return;
    }

    cert = tls_check_certificate(this_object());
    if (!cert)
        fail("No certificate.");
    else if (!cert[0] != test[2])
        fail(sprintf("tls_check_certificate() returned %d.", cert[0]));
    else
        __MASTER_OBJECT__->next_test();
    destruct(this_object());
}

void check_errors()
{
    foreach (mixed opts: ({
        (<tls_init_connection_options> hostname: ""),
        (<tls_init_connection_options> hostname: "mud.example\0.org"),
        (<tls_init_connection_options> hostname: "m\u00fcd.example"),
        (<tls_init_connection_options> hostname: "a" * 256),
        (<wrong_options> hostname: "mud.example"),
    }))
    {
        if (!catch(tls_init_connection(this_object(), opts); nolog))
            fail(sprintf("No error for %Q.", opts));
        if (tls_query_connection_state(this_object()))
            fail(sprintf("TLS was started for %Q.", opts));
    }
}

void wait_for_connection()
{
    if (tls_query_connection_state(this_object()) == 1)
        __MASTER_OBJECT__->run_gc(this_object());
    else
        call_out("wait_for_connection", __ALARM_TIME__);
}

void check_after_gc()
{
    /* The hostname must still be there. */
    int result = tls_check_certificate(this_object())[0];

    if (!result)
        fail("Certificate mismatch wasn't detected after garbage collection.");
    else
    {
        msg("Success.\n");
        shutdown(0);
    }
}

void client_logon()
{
    string hostname = __MASTER_OBJECT__->query_test()[0];
    int result;

    check_errors();

    if (client_mode == MODE_GC)
    {
        /* Create a string, that is only referenced by the connection. */
        result = tls_init_connection(this_object(),
            (<tls_init_connection_options> hostname: sprintf("gc%d.example", random(1000))));
        call_out("wait_for_connection", 0);
    }
    else if (!hostname)
        result = tls_init_connection(this_object(), #'check_connection, "extra", 42);
    else
        /* Use a fresh copy of the string, so the garbage collection at
         * the end will find it, if it wasn't freed with the connection.
         */
        result = tls_init_connection(this_object(),
            (<tls_init_connection_options> hostname: sprintf("%s", hostname)),
            #'check_connection, "extra", 42);

    if (result < 0)
        fail(sprintf("tls_init_connection() failed: %s", tls_error(result) || "?"));
}

void start_client()
{
    is_client = 1;
    client_mode = __MASTER_OBJECT__->query_mode();
    net_connect("127.0.0.1", efun::driver_info(DI_MUD_PORTS)[0]);
}

int logon(int flag)
{
    configure_interactive(this_object(), IC_TELNET_ENABLED, 0);
    configure_interactive(this_object(), IC_ENCODING, "ISO-8859-1");
    configure_interactive(this_object(), IC_PROMPT, "");
    configure_object(this_object(), OC_COMMANDS_ENABLED, 1);

    if (is_client)
        client_logon();
    else
        server_logon();
    return 1;
}
