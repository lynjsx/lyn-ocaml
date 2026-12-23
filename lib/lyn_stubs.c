/* Zero-dependency C stubs for Lyn-OCaml: OS CSPRNG + SQLite3 C API bindings. */
#ifndef _GNU_SOURCE
#define _GNU_SOURCE /* O_PATH */
#endif
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/custom.h>
#include <caml/threads.h>

#include <sqlite3.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <stdio.h>
#include <time.h>

#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
#include <stdlib.h>
static int fill_csprng(unsigned char *buf, size_t len) {
    arc4random_buf(buf, len);
    return 0;
}
#else
#include <fcntl.h>
#include <unistd.h>
static int fill_csprng(unsigned char *buf, size_t len) {
    int fd = open("/dev/urandom", O_RDONLY);
    if (fd < 0) return -1;
    size_t got = 0;
    while (got < len) {
        ssize_t n = read(fd, buf + got, len - got);
        if (n <= 0) { close(fd); return -1; }
        got += (size_t)n;
    }
    close(fd);
    return 0;
}
#endif

CAMLprim value lyn_random_bytes(value v_len) {
    CAMLparam1(v_len);
    CAMLlocal1(res);
    intnat len = Long_val(v_len);
    if (len < 0) len = 0;
    res = caml_alloc_string((mlsize_t)len);
    if (len > 0) {
        if (fill_csprng((unsigned char *)Bytes_val(res), (size_t)len) != 0) {
            caml_failwith("OS CSPRNG unavailable");
        }
    }
    CAMLreturn(res);
}

/* A connection: SQLite's, when what runs on it has to end (0: whenever it is done), and when the other threads last had
   their turn */
typedef struct {
    sqlite3 *db;
    double until, turn;
} lyn_db;

/* Custom block wrapping lyn_db* */
#define Conn_val(v) (*((lyn_db **)Data_custom_val(v)))
#define Db_val(v) (Conn_val(v) ? Conn_val(v)->db : NULL)

static double seconds(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (double)t.tv_sec + (double)t.tv_nsec / 1e9;
}

static void finalize_db(value v) {
    lyn_db *c = Conn_val(v);
    if (c != NULL) {
        Conn_val(v) = NULL;
        sqlite3_close_v2(c->db);
        free(c);
    }
}

static struct custom_operations db_ops = {
    "lyn.sqlite3.db",
    finalize_db,
    custom_compare_default,
    custom_hash_default,
    custom_serialize_default,
    custom_deserialize_default,
    custom_compare_ext_default,
    custom_fixed_length_default
};

/* What went wrong, whole (its text can be longer than any buffer, and cut in the middle of a character) */
CAMLnoreturn_start static void db_fail(const char *what, const char *why) CAMLnoreturn_end;
static void db_fail(const char *what, const char *why) {
    caml_failwith_value(caml_alloc_sprintf("%s: %s", what, why));
}

/* A copy of an OCaml text for SQLite, freed by the caller: SQLite can wait in the middle of reading it (busy, below),
   and then OCaml may move the original. A NUL would end the statement or the path there without a word. */
static char *c_text(value v, const char *what) {
    mlsize_t n = caml_string_length(v);
    if (n > 1000000000) db_fail(what, "it is longer than SQLite takes");
    if (!caml_string_is_c_safe(v)) db_fail(what, "it holds a NUL character");
    char *s = malloc(n + 1);
    if (!s) caml_raise_out_of_memory();
    memcpy(s, String_val(v), n + 1);
    return s;
}

/* Another process holds the database: wait up to 5 s, and let the other threads go on with their requests. (No OCaml
   value is in SQLite's hands while it waits: statements are copies, values are bound as copies.) */
static int busy(void *nothing, int times) {
    static const int waits[] = { 1, 2, 5, 10, 15, 20, 25, 25, 25, 50, 50 };
    int waited = 0, ms = 100;
    (void)nothing;
    for (int i = 0; i < times; i++) waited += i < 11 ? waits[i] : 100;
    if (waited >= 5000) return 0;
    if (times < 11) ms = waits[times];
    caml_enter_blocking_section();
    sqlite3_sleep(ms);
    caml_leave_blocking_section();
    return 1;
}

/* SQLite asks this again and again while a statement runs. One that takes long gives the other threads a turn every
   10 ms, as busy does: a page that needs no database doesn't wait for it, and a server that is told to stop hears it.
   Past its time it is stopped. */
static int progress(void *p) {
    lyn_db *c = p;
    double t = seconds();
    if (c->until > 0 && t > c->until) return 1;
    if (t - c->turn >= 0.01) {
        caml_enter_blocking_section();
        sqlite3_sleep(1);
        caml_leave_blocking_section();
        c->turn = seconds();
    }
    return 0;
}

/* look: only for reading what is there. It makes no file, and leaves the way the file is written (its journal) alone. */
CAMLprim value lyn_sqlite_open(value v_path, value v_look) {
    CAMLparam2(v_path, v_look);
    CAMLlocal1(v_db);
    int look = Bool_val(v_look), on = 1;
    char *path = c_text(v_path, "SQLite open error");
    sqlite3 *db = NULL;
    int rc = sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE | (look ? 0 : SQLITE_OPEN_CREATE) | SQLITE_OPEN_FULLMUTEX, NULL);
    free(path);
    if (rc == SQLITE_OK) {
        sqlite3_busy_handler(db, busy, NULL);
        if (look) {
            sqlite3_db_config(db, SQLITE_DBCONFIG_NO_CKPT_ON_CLOSE, 1, NULL);
            sqlite3_exec(db, "PRAGMA query_only=ON", NULL, NULL, NULL);
        } else sqlite3_exec(db, "PRAGMA journal_mode=WAL; PRAGMA foreign_keys=ON;", NULL, NULL, NULL);
        /* closing must not delete the -wal file by its name: when the database was replaced, that name is the new one's */
        sqlite3_file_control(db, "main", SQLITE_FCNTL_PERSIST_WAL, &on);
        /* a file that isn't a database opens too: only reading it tells */
        rc = sqlite3_exec(db, "SELECT count(*) FROM sqlite_master", NULL, NULL, NULL);
    }
    if (rc != SQLITE_OK) {
        value why = caml_copy_string(db ? sqlite3_errmsg(db) : "sqlite3_open_v2 failed");
        if (db) sqlite3_close_v2(db);
        caml_failwith_value(caml_alloc_sprintf("SQLite open error: %s", String_val(why)));
    }
    lyn_db *c = calloc(1, sizeof *c);
    if (!c) { sqlite3_close_v2(db); caml_raise_out_of_memory(); }
    c->db = db;
    c->turn = seconds();
    sqlite3_progress_handler(db, 1000, progress, c);
    v_db = caml_alloc_custom(&db_ops, sizeof(lyn_db *), 0, 1);
    Conn_val(v_db) = c;
    CAMLreturn(v_db);
}

CAMLprim value lyn_sqlite_close(value v_db) {
    CAMLparam1(v_db);
    finalize_db(v_db);
    CAMLreturn(Val_unit);
}

/* What runs on it from now on has this many seconds (0: as long as it takes) */
CAMLprim value lyn_sqlite_limit(value v_db, value v_seconds) {
    lyn_db *c = Conn_val(v_db);
    double s = Double_val(v_seconds);
    if (c) c->until = s > 0 ? seconds() + s : 0;
    return Val_unit;
}

/* Whether that time is over */
CAMLprim value lyn_sqlite_over(value v_db) {
    lyn_db *c = Conn_val(v_db);
    return Val_bool(c && c->until > 0 && seconds() > c->until);
}

/* Sql_value representation in OCaml:
   type sql_val =
     | Null              (Val_int 0)
     | Int of int64      (Tag 0, 1 field: int64)
     | Float of float    (Tag 1, 1 field: float)
     | Text of string    (Tag 2, 1 field: string)
     | Blob of string    (Tag 3, 1 field: string)
*/
static int bind_params(sqlite3_stmt *stmt, value v_params) {
    mlsize_t n = Wosize_val(v_params);
    /* a value too few would be NULL, and one too many would be lost: neither is what was meant */
    if ((mlsize_t)sqlite3_bind_parameter_count(stmt) != n) return SQLITE_RANGE;
    for (mlsize_t i = 0; i < n; i++) {
        value p = Field(v_params, i);
        int idx = (int)i + 1;
        int rc = SQLITE_OK;
        if (Is_long(p)) {
            rc = sqlite3_bind_null(stmt, idx);
        } else {
            switch (Tag_val(p)) {
                case 0: /* Int of int64 */
                    rc = sqlite3_bind_int64(stmt, idx, Int64_val(Field(p, 0)));
                    break;
                case 1: /* Float of float */
                    rc = sqlite3_bind_double(stmt, idx, Double_val(Field(p, 0)));
                    break;
                case 2: /* Text of string */ {
                    value s = Field(p, 0);
                    rc = sqlite3_bind_text64(stmt, idx, String_val(s), caml_string_length(s), SQLITE_TRANSIENT, SQLITE_UTF8);
                    break;
                }
                case 3: /* Blob of string */ {
                    value s = Field(p, 0);
                    rc = sqlite3_bind_blob64(stmt, idx, String_val(s), caml_string_length(s), SQLITE_TRANSIENT);
                    break;
                }
                default:
                    rc = sqlite3_bind_null(stmt, idx);
                    break;
            }
        }
        if (rc != SQLITE_OK) return rc;
    }
    return SQLITE_OK;
}

/* Whether SQL goes on after its first statement: with more than blanks, comments and ; */
static int more_sql(const char *s) {
    for (;;) {
        while (*s == ' ' || (*s >= '\t' && *s <= '\r') || *s == ';') s++;
        if (s[0] == '-' && s[1] == '-') {
            while (*s && *s != '\n') s++;
        } else if (s[0] == '/' && s[1] == '*') {
            const char *e = strstr(s + 2, "*/");
            if (!e) return 0;
            s = e + 2;
        } else return *s != 0;
    }
}

/* One statement with its values, or a Failure */
static sqlite3_stmt *prepare(sqlite3 *db, value v_sql, value v_params) {
    CAMLparam2(v_sql, v_params);
    sqlite3_stmt *stmt = NULL;
    const char *tail = NULL;
    char *sql = c_text(v_sql, "SQLite prepare error");
    int rc = sqlite3_prepare_v2(db, sql, -1, &stmt, &tail);
    int more = tail && more_sql(tail);
    free(sql);
    if (rc != SQLITE_OK) db_fail("SQLite prepare error", sqlite3_errmsg(db));
    if (stmt == NULL || more) {
        sqlite3_finalize(stmt);
        caml_failwith("SQLite: one statement at a time here");
    }
    rc = bind_params(stmt, v_params);
    if (rc != SQLITE_OK) {
        sqlite3_finalize(stmt);
        caml_failwith(rc == SQLITE_RANGE ? "SQLite: the number of values differs from the number of ? in the statement"
                      : rc == SQLITE_TOOBIG ? "SQLite: a value is too long" : "SQLite bind error");
    }
    CAMLreturnT(sqlite3_stmt *, stmt);
}

CAMLprim value lyn_sqlite_exec_batch(value v_db, value v_sql) {
    CAMLparam2(v_db, v_sql);
    sqlite3 *db = Db_val(v_db);
    if (!db) caml_failwith("SQLite database is closed");
    char *sql = c_text(v_sql, "SQLite exec error");
    Conn_val(v_db)->turn = seconds();
    int rc = sqlite3_exec(db, sql, NULL, NULL, NULL);
    free(sql);
    if (rc != SQLITE_OK) db_fail("SQLite exec error", sqlite3_errmsg(db));
    CAMLreturn(Val_unit);
}

CAMLprim value lyn_sqlite_execute(value v_db, value v_sql, value v_params) {
    CAMLparam3(v_db, v_sql, v_params);
    sqlite3 *db = Db_val(v_db);
    if (!db) caml_failwith("SQLite database is closed");
    sqlite3_stmt *stmt = prepare(db, v_sql, v_params);
    int rc;
    Conn_val(v_db)->turn = seconds();
    rc = sqlite3_step(stmt);
    int changes = sqlite3_changes(db);
    sqlite3_finalize(stmt);
    if (rc != SQLITE_DONE && rc != SQLITE_ROW) {
        db_fail("SQLite step error", sqlite3_errmsg(db));
    }
    CAMLreturn(Val_int(changes));
}

CAMLprim value lyn_sqlite_last_insert_rowid(value v_db) {
    CAMLparam1(v_db);
    sqlite3 *db = Db_val(v_db);
    if (!db) CAMLreturn(caml_copy_int64(0));
    CAMLreturn(caml_copy_int64((int64_t)sqlite3_last_insert_rowid(db)));
}

/* Returns (col_names : string array) * (rows : sql_val array list) * how many there were. Of the rows only the first
   v_keep are made into values (all of them when it is negative). */
CAMLprim value lyn_sqlite_query(value v_db, value v_sql, value v_params, value v_keep) {
    CAMLparam4(v_db, v_sql, v_params, v_keep);
    CAMLlocal5(v_cols, v_rows, v_row, v_cell, v_cons);
    CAMLlocal2(v_tmp, v_pair);

    sqlite3 *db = Db_val(v_db);
    if (!db) caml_failwith("SQLite database is closed");
    sqlite3_stmt *stmt = prepare(db, v_sql, v_params);
    int rc;

    int ncols = sqlite3_column_count(stmt);
    v_cols = caml_alloc((mlsize_t)ncols, 0);
    for (int i = 0; i < ncols; i++) {
        const char *cname = sqlite3_column_name(stmt, i);
        v_tmp = caml_copy_string(cname ? cname : "");
        Store_field(v_cols, i, v_tmp);
    }

    v_rows = Val_emptylist;
    long keep = Long_val(v_keep), count = 0;
    Conn_val(v_db)->turn = seconds();
    while ((rc = sqlite3_step(stmt)) == SQLITE_ROW) {
        if (count++ >= keep && keep >= 0) continue;
        v_row = caml_alloc((mlsize_t)ncols, 0);
        for (int i = 0; i < ncols; i++) {
            int ctype = sqlite3_column_type(stmt, i);
            switch (ctype) {
                case SQLITE_NULL:
                    v_cell = Val_int(0);
                    break;
                case SQLITE_INTEGER:
                    v_tmp = caml_copy_int64((int64_t)sqlite3_column_int64(stmt, i));
                    v_cell = caml_alloc(1, 0);
                    Store_field(v_cell, 0, v_tmp);
                    break;
                case SQLITE_FLOAT:
                    v_tmp = caml_copy_double(sqlite3_column_double(stmt, i));
                    v_cell = caml_alloc(1, 1);
                    Store_field(v_cell, 0, v_tmp);
                    break;
                case SQLITE_TEXT: {
                    const unsigned char *txt = sqlite3_column_text(stmt, i);
                    int nbytes = sqlite3_column_bytes(stmt, i);
                    v_tmp = caml_alloc_string((mlsize_t)nbytes);
                    if (nbytes > 0 && txt) memcpy((char *)Bytes_val(v_tmp), txt, (size_t)nbytes);
                    v_cell = caml_alloc(1, 2);
                    Store_field(v_cell, 0, v_tmp);
                    break;
                }
                case SQLITE_BLOB: {
                    const void *blob = sqlite3_column_blob(stmt, i);
                    int nbytes = sqlite3_column_bytes(stmt, i);
                    v_tmp = caml_alloc_string((mlsize_t)nbytes);
                    if (nbytes > 0 && blob) memcpy((char *)Bytes_val(v_tmp), blob, (size_t)nbytes);
                    v_cell = caml_alloc(1, 3);
                    Store_field(v_cell, 0, v_tmp);
                    break;
                }
                default:
                    v_cell = Val_int(0);
                    break;
            }
            Store_field(v_row, i, v_cell);
        }
        v_cons = caml_alloc(2, 0);
        Store_field(v_cons, 0, v_row);
        Store_field(v_cons, 1, v_rows);
        v_rows = v_cons;
    }

    sqlite3_finalize(stmt);
    if (rc != SQLITE_DONE) {
        db_fail("SQLite query error", sqlite3_errmsg(db));
    }

    v_pair = caml_alloc(3, 0);
    Store_field(v_pair, 0, v_cols);
    Store_field(v_pair, 1, v_rows);
    Store_field(v_pair, 2, Val_long(count));
    CAMLreturn(v_pair);
}

/* SHA-256 and PBKDF2: a password is hashed with 600,000 rounds, which has to be fast and not stop other threads */
static const uint32_t K256[64] = {
    0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
    0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
    0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
    0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2 };

#define ROR(x, n) (((x) >> (n)) | ((x) << (32 - (n))))

static void sha_block(uint32_t h[8], const unsigned char *p) {
    uint32_t w[64], a[8];
    for (int i = 0; i < 16; i++) w[i] = ((uint32_t)p[4*i] << 24) | ((uint32_t)p[4*i+1] << 16) | ((uint32_t)p[4*i+2] << 8) | p[4*i+3];
    for (int i = 16; i < 64; i++) {
        uint32_t s0 = ROR(w[i-15], 7) ^ ROR(w[i-15], 18) ^ (w[i-15] >> 3), s1 = ROR(w[i-2], 17) ^ ROR(w[i-2], 19) ^ (w[i-2] >> 10);
        w[i] = w[i-16] + s0 + w[i-7] + s1;
    }
    memcpy(a, h, 32);
    for (int i = 0; i < 64; i++) {
        uint32_t t1 = a[7] + (ROR(a[4], 6) ^ ROR(a[4], 11) ^ ROR(a[4], 25)) + ((a[4] & a[5]) ^ (~a[4] & a[6])) + K256[i] + w[i];
        uint32_t t2 = (ROR(a[0], 2) ^ ROR(a[0], 13) ^ ROR(a[0], 22)) + ((a[0] & a[1]) ^ (a[0] & a[2]) ^ (a[1] & a[2]));
        a[7] = a[6]; a[6] = a[5]; a[5] = a[4]; a[4] = a[3] + t1; a[3] = a[2]; a[2] = a[1]; a[1] = a[0]; a[0] = t1 + t2;
    }
    for (int i = 0; i < 8; i++) h[i] += a[i];
}

static const uint32_t H0[8] = { 0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19 };

/* Hashes n bytes after `before` bytes already taken into h */
static void sha_finish(uint32_t h[8], const unsigned char *p, size_t n, size_t before, unsigned char out[32]) {
    unsigned char last[128];
    size_t whole = n / 64, rest = n % 64, size = rest < 56 ? 64 : 128;
    uint64_t bits = (uint64_t)(n + before) * 8;
    for (size_t i = 0; i < whole; i++) sha_block(h, p + 64 * i);
    memset(last, 0, sizeof last);
    memcpy(last, p + 64 * whole, rest);
    last[rest] = 0x80;
    for (int i = 0; i < 8; i++) last[size - 1 - i] = (unsigned char)(bits >> (8 * i));
    for (size_t i = 0; i < size; i += 64) sha_block(h, last + i);
    for (int i = 0; i < 8; i++) { out[4*i] = h[i] >> 24; out[4*i+1] = h[i] >> 16; out[4*i+2] = h[i] >> 8; out[4*i+3] = h[i]; }
}

CAMLprim value lyn_sha256(value v) {
    CAMLparam1(v);
    CAMLlocal1(res);
    uint32_t h[8];
    unsigned char out[32];
    memcpy(h, H0, 32);
    sha_finish(h, (const unsigned char *)String_val(v), caml_string_length(v), 0, out);
    res = caml_alloc_string(32);
    memcpy(Bytes_val(res), out, 32);
    CAMLreturn(res);
}

static void hmac_key(const unsigned char *key, size_t n, uint32_t in[8], uint32_t out[8]) {
    unsigned char k[64], pad[64], d[32];
    memset(k, 0, 64);
    if (n > 64) { uint32_t h[8]; memcpy(h, H0, 32); sha_finish(h, key, n, 0, d); memcpy(k, d, 32); } else memcpy(k, key, n);
    memcpy(in, H0, 32); memcpy(out, H0, 32);
    for (int i = 0; i < 64; i++) pad[i] = k[i] ^ 0x36;
    sha_block(in, pad);
    for (int i = 0; i < 64; i++) pad[i] = k[i] ^ 0x5c;
    sha_block(out, pad);
}

static void hmac(const uint32_t in[8], const uint32_t out[8], const unsigned char *m, size_t n, unsigned char r[32]) {
    uint32_t h[8];
    unsigned char d[32];
    memcpy(h, in, 32); sha_finish(h, m, n, 64, d);
    memcpy(h, out, 32); sha_finish(h, d, 32, 64, r);
}

CAMLprim value lyn_pbkdf2(value v_pass, value v_salt, value v_rounds, value v_len) {
    CAMLparam4(v_pass, v_salt, v_rounds, v_len);
    CAMLlocal1(res);
    uint32_t in[8], out[8];
    size_t len = Long_val(v_len), salt = caml_string_length(v_salt);
    long rounds = Long_val(v_rounds);
    if (len < 1 || len > 64 || salt > 256 || rounds < 1) caml_invalid_argument("pbkdf2");
    unsigned char first[260], u[32], t[32], r[64];
    hmac_key((const unsigned char *)String_val(v_pass), caml_string_length(v_pass), in, out);
    memcpy(first, String_val(v_salt), salt);
    caml_enter_blocking_section();
    for (size_t b = 0; b * 32 < len; b++) {
        first[salt] = first[salt + 1] = first[salt + 2] = 0; first[salt + 3] = (unsigned char)(b + 1);
        hmac(in, out, first, salt + 4, u);
        memcpy(t, u, 32);
        for (long i = 1; i < rounds; i++) { hmac(in, out, u, 32, u); for (int j = 0; j < 32; j++) t[j] ^= u[j]; }
        memcpy(r + 32 * b, t, 32);
    }
    caml_leave_blocking_section();
    res = caml_alloc_string(len);
    memcpy(Bytes_val(res), r, len);
    CAMLreturn(res);
}

/* Studio's SQL Runner: how many statements a text holds (0, 1, or 2 for more), and whether the first only reads.
   Returns (count, readonly). Only the first is prepared: SQLite carries out some PRAGMAs as it prepares them. */
CAMLprim value lyn_sqlite_inspect(value v_db, value v_sql) {
    CAMLparam2(v_db, v_sql);
    CAMLlocal1(res);
    sqlite3 *db = Db_val(v_db);
    if (!db) caml_failwith("SQLite database is closed");
    char *sql = c_text(v_sql, "SQLite prepare error");
    sqlite3_stmt *stmt = NULL;
    const char *tail = NULL;
    int rc = sqlite3_prepare_v2(db, sql, -1, &stmt, &tail);
    int count = stmt ? 1 + (tail && more_sql(tail)) : 0, readonly = !stmt || sqlite3_stmt_readonly(stmt);
    sqlite3_finalize(stmt);
    free(sql);
    if (rc != SQLITE_OK) db_fail("SQLite prepare error", sqlite3_errmsg(db));
    res = caml_alloc_tuple(2);
    Store_field(res, 0, Val_int(count));
    Store_field(res, 1, Val_bool(readonly));
    CAMLreturn(res);
}

CAMLprim value lyn_sqlite_total_changes(value v_db) {
    CAMLparam1(v_db);
    sqlite3 *db = Db_val(v_db);
    if (!db) caml_failwith("SQLite database is closed");
    CAMLreturn(Val_long(sqlite3_total_changes(db)));
}

/* A process of its own (Studio's live demos): fork, and in the child only what is safe after fork in a program with
   threads: a session (and process group) of its own, stdin/stdout/stderr from the three descriptors, the folder,
   limits (CPU seconds, the size of every file it writes, its output too, and on Linux its address space; 0 leaves one
   as it is; no core files), no file of the server's open but 0, 1 and 2 (its sockets, the database), signals as a new
   program has them, then execve. 127 when it can't be run. Returns the pid. */
#include <sys/resource.h>
#include <unistd.h>
#include <signal.h>
#include <errno.h>

static char **lyn_strings(value v) {
    mlsize_t n = Wosize_val(v);
    char **a = malloc((n + 1) * sizeof(char *));
    if (!a) caml_raise_out_of_memory();
    for (mlsize_t i = 0; i < n; i++) a[i] = strdup(String_val(Field(v, i)));
    a[n] = NULL;
    return a;
}

static void lyn_free_strings(char **a) {
    for (char **p = a; *p; p++) free(*p);
    free(a);
}

static void lyn_limit(int resource, long n) {
    struct rlimit r;
    r.rlim_cur = r.rlim_max = (rlim_t)n;
    setrlimit(resource, &r);
}

CAMLprim value lyn_spawn(value v_argv, value v_env, value v_cwd, value v_fds, value v_limits) {
    CAMLparam5(v_argv, v_env, v_cwd, v_fds, v_limits);
    char **argv = lyn_strings(v_argv), **envp = lyn_strings(v_env);
    char *cwd = strdup(String_val(v_cwd));
    int in = Int_val(Field(v_fds, 0)), out = Int_val(Field(v_fds, 1)), err = Int_val(Field(v_fds, 2));
    long memory = Long_val(Field(v_limits, 0)), cpu = Long_val(Field(v_limits, 1)), file = Long_val(Field(v_limits, 2));
    long most = sysconf(_SC_OPEN_MAX);
    if (most < 0 || most > 65536) most = 65536;
    pid_t pid = fork();
    if (pid == 0) {
        sigset_t none;
        setsid();
        if (dup2(in, 0) < 0 || dup2(out, 1) < 0 || dup2(err, 2) < 0 || chdir(cwd) != 0) _exit(127);
        lyn_limit(RLIMIT_CORE, 0);
        if (cpu > 0) lyn_limit(RLIMIT_CPU, cpu);
        if (file > 0) lyn_limit(RLIMIT_FSIZE, file);
#ifdef __linux__
        if (memory > 0) lyn_limit(RLIMIT_AS, memory);
#else
        (void)memory;
#endif
        for (long fd = 3; fd < most; fd++) close((int)fd);
        for (int s = 1; s < NSIG; s++) signal(s, SIG_DFL);
        sigemptyset(&none);
        sigprocmask(SIG_SETMASK, &none, NULL);
        execve(argv[0], argv, envp);
        _exit(127);
    }
    int why = errno;
    lyn_free_strings(argv);
    lyn_free_strings(envp);
    free(cwd);
    if (pid < 0) caml_failwith(strerror(why));
    CAMLreturn(Val_int(pid));
}

/* A lock on an open file that the system gives back when its last descriptor closes, also when the process dies
   (flock, not Unix.lockf: that one is lost as soon as the process closes any other descriptor of the file). Never
   waits: false when another holds it. */
#include <sys/file.h>
CAMLprim value lyn_flock(value v_fd, value v_exclusive) {
    return Val_bool(flock(Int_val(v_fd), (Bool_val(v_exclusive) ? LOCK_EX : LOCK_SH) | LOCK_NB) == 0);
}

/* Seconds of a clock that nobody sets */
CAMLprim value lyn_seconds(value unit) {
    (void)unit;
    return caml_copy_double(seconds());
}

/* Whether a transaction is open on the connection */
CAMLprim value lyn_sqlite_in_transaction(value v_db) {
    sqlite3 *db = Db_val(v_db);
    return Val_bool(db && !sqlite3_get_autocommit(db));
}

/* ---- what a demo from a repository may do (lib/confine.ml) ----
   Each of these is for good, for this process and all it starts, and gives "" or why it can't be done. */

static value lyn_why(const char *what, const char *why) {
    char text[600];
    snprintf(text, sizeof(text), "%s: %s", what, why);
    return caml_copy_string(text);
}

/* No file grows any more, and none is made that has something in it */
CAMLprim value lyn_no_files(value unit) {
    struct rlimit none = {0, 0};
    (void)unit;
    return setrlimit(RLIMIT_FSIZE, &none) == 0 ? caml_copy_string("") : lyn_why("setrlimit", strerror(errno));
}

#if defined(__APPLE__)
#include <libproc.h>
#include <sandbox.h>

CAMLprim value lyn_system(value unit) { (void)unit; return caml_copy_string("macos"); }

CAMLprim value lyn_sandbox_init(value v_profile) {
    CAMLparam1(v_profile);
    CAMLlocal1(res);
    char *why = NULL;
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations" /* there is no other way into it from C, and macOS uses it itself */
    if (sandbox_init(String_val(v_profile), 0, &why) == 0) res = caml_copy_string("");
    else res = lyn_why("sandbox_init", why ? why : "it fails");
    if (why) sandbox_free_error(why);
#pragma clang diagnostic pop
    CAMLreturn(res);
}

/* The memory a process uses, in bytes; 0 when it isn't known. (Linux keeps a limit itself, see lyn_spawn.) */
CAMLprim value lyn_resident(value v_pid) {
    struct proc_taskinfo t;
    int n = proc_pidinfo(Int_val(v_pid), PROC_PIDTASKINFO, 0, &t, sizeof(t));
    return Val_long(n == (int)sizeof(t) ? (long)t.pti_resident_size : 0);
}
#else
CAMLprim value lyn_resident(value v_pid) { (void)v_pid; return Val_long(0); }
CAMLprim value lyn_sandbox_init(value v_profile) { (void)v_profile; return lyn_why("sandbox_init", "it is macOS's"); }
#endif

#if defined(__linux__) && (defined(__x86_64__) || defined(__aarch64__))
#include <fcntl.h>
#include <stddef.h>
#include <linux/audit.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <sys/prctl.h>
#include <sys/stat.h>
#include <sys/syscall.h>

#if defined(__x86_64__)
#define LYN_HERE AUDIT_ARCH_X86_64
#else
#define LYN_HERE AUDIT_ARCH_AARCH64
#endif
#define LYN_LOW(arg) (uint32_t)(offsetof(struct seccomp_data, args) + (arg) * 8) /* (both are little-endian) */

CAMLprim value lyn_system(value unit) { (void)unit; return caml_copy_string("linux"); }

/* Which files: a filter of calls sees numbers and no names; Landlock does (Linux 5.13) */
#ifndef SYS_landlock_create_ruleset
#define SYS_landlock_create_ruleset 444
#define SYS_landlock_add_rule 445
#define SYS_landlock_restrict_self 446
#endif
enum { LYN_EXECUTE = 1, LYN_WRITE = 2, LYN_READ = 4, LYN_LIST = 8, LYN_ALL = (1 << 13) - 1 };
struct lyn_handled { uint64_t access; };
struct lyn_beneath { uint64_t allowed; int32_t parent; } __attribute__((packed));

CAMLprim value lyn_has_landlock(value unit) {
    (void)unit;
    return syscall(SYS_landlock_create_ruleset, NULL, 0, 1) >= 1 ? caml_copy_string("") : lyn_why("this Linux has no Landlock", strerror(errno));
}

/* v_paths: (path, what may be done with it and all below it: 0 read, 1 read and run, 2 everything) */
CAMLprim value lyn_landlock(value v_paths) {
    CAMLparam1(v_paths);
    struct lyn_handled all = {LYN_ALL};
    static const uint64_t MAY[] = {LYN_READ | LYN_LIST, LYN_READ | LYN_LIST | LYN_EXECUTE, LYN_ALL};
    int set = (int)syscall(SYS_landlock_create_ruleset, &all, sizeof(all), 0);
    int ok = set >= 0;
    for (mlsize_t i = 0; ok && i < Wosize_val(v_paths); i++) {
        value one = Field(v_paths, i);
        struct stat st;
        struct lyn_beneath b = {MAY[Int_val(Field(one, 1))], open(String_val(Field(one, 0)), O_PATH | O_CLOEXEC)};
        if (b.parent < 0) continue; /* what isn't there isn't allowed */
        if (fstat(b.parent, &st) != 0 || !S_ISDIR(st.st_mode)) b.allowed &= LYN_EXECUTE | LYN_WRITE | LYN_READ;
        ok = syscall(SYS_landlock_add_rule, set, 1, &b, 0) == 0;
        close(b.parent);
    }
    ok = ok && prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) == 0 && syscall(SYS_landlock_restrict_self, set, 0) == 0;
    int why = errno;
    if (set >= 0) close(set);
    CAMLreturn(ok ? caml_copy_string("") : lyn_why("Landlock", strerror(why)));
}

static struct sock_filter lyn_rules[256];
static unsigned short lyn_n;
static void lyn_rule(uint16_t code, uint32_t k, uint8_t yes, uint8_t no) { lyn_rules[lyn_n++] = (struct sock_filter)BPF_JUMP(code, k, yes, no); }
static void lyn_load(uint32_t at) { lyn_rule(BPF_LD | BPF_W | BPF_ABS, at, 0, 0); }
static void lyn_answer(uint32_t what) { lyn_rule(BPF_RET | BPF_K, what, 0, 0); }
#define LYN_IS (BPF_JMP | BPF_JEQ | BPF_K)
#define LYN_REFUSE (SECCOMP_RET_ERRNO | EPERM)

/* Opening is for reading: flags is the argument with O_RDONLY and the rest */
static void lyn_only_reading(uint32_t nr, uint32_t flags) {
    lyn_rule(LYN_IS, nr, 0, 4);
    lyn_load(LYN_LOW(flags));
    lyn_rule(BPF_JMP | BPF_JSET | BPF_K, O_WRONLY | O_RDWR | O_CREAT | O_TRUNC, 0, 1); /* (O_TMPFILE needs one of these to write) */
    lyn_answer(LYN_REFUSE);
    lyn_answer(SECCOMP_RET_ALLOW);
}

/* Which calls: with v_draws only those that drawing a page needs, else all but those for the network and other
   processes' memory. (Threads too: the
   filter is for all there are, and those made later have it.) */
CAMLprim value lyn_seccomp(value v_draws) {
    static const int NOT[] = {SYS_socket, SYS_connect, SYS_bind, SYS_listen, SYS_sendto, SYS_sendmsg, SYS_ptrace,
                              SYS_process_vm_readv, SYS_process_vm_writev, 425 /* io_uring_setup */, 438 /* pidfd_getfd */};
    static const int MAY[] = {
        SYS_read, SYS_write, SYS_readv, SYS_writev, SYS_pread64, SYS_lseek, SYS_close, SYS_fstat, SYS_newfstatat, SYS_statx, SYS_faccessat,
        SYS_readlinkat, SYS_getcwd, SYS_getdents64, SYS_dup, SYS_ppoll, SYS_mmap, SYS_mprotect, SYS_munmap, SYS_mremap, SYS_madvise,
        SYS_brk, SYS_rt_sigaction, SYS_rt_sigprocmask, SYS_rt_sigreturn, SYS_sigaltstack, SYS_futex, SYS_clock_gettime, SYS_clock_getres,
        SYS_clock_nanosleep, SYS_nanosleep, SYS_gettimeofday, SYS_getrandom, SYS_getpid, SYS_getppid, SYS_gettid, SYS_getuid, SYS_geteuid,
        SYS_getgid, SYS_getegid, SYS_uname, SYS_sysinfo, SYS_sched_yield, SYS_sched_getaffinity, SYS_getrusage, SYS_set_robust_list,
        SYS_set_tid_address, SYS_restart_syscall, SYS_exit, SYS_exit_group, SYS_setitimer, SYS_pselect6, SYS_membarrier,
        439 /* faccessat2 */, 334 /* rseq on x86-64 */, 293 /* and on ARM */,
#if defined(__x86_64__)
        SYS_stat, SYS_lstat, SYS_access, SYS_readlink, SYS_poll, SYS_select, SYS_time, SYS_alarm, SYS_dup2, SYS_arch_prctl,
#endif
    };
    lyn_n = 0;
    lyn_load(offsetof(struct seccomp_data, arch));
    lyn_rule(LYN_IS, LYN_HERE, 1, 0);
    lyn_answer(LYN_REFUSE);
    lyn_load(offsetof(struct seccomp_data, nr));
    if (!Bool_val(v_draws)) {
        lyn_rule(BPF_JMP | BPF_JGE | BPF_K, 0x40000000, 0, 1); /* the same calls with other numbers (x32) */
        lyn_answer(LYN_REFUSE);
        for (size_t i = 0; i < sizeof(NOT) / sizeof(*NOT); i++) { lyn_rule(LYN_IS, (uint32_t)NOT[i], 0, 1); lyn_answer(LYN_REFUSE); }
        lyn_answer(SECCOMP_RET_ALLOW);
    } else {
        for (size_t i = 0; i < sizeof(MAY) / sizeof(*MAY); i++) {
#if defined(__x86_64__)
            if (MAY[i] == 293) continue; /* (pipe2 here) */
#else
            if (MAY[i] == 334) continue;
#endif
            lyn_rule(LYN_IS, (uint32_t)MAY[i], 0, 1);
            lyn_answer(SECCOMP_RET_ALLOW);
        }
        /* its own limits may be read, and nobody's set */
        lyn_rule(LYN_IS, SYS_prlimit64, 0, 6);
        lyn_load(LYN_LOW(2));
        lyn_rule(LYN_IS, 0, 0, 3);
        lyn_load(LYN_LOW(2) + 4);
        lyn_rule(LYN_IS, 0, 0, 1);
        lyn_answer(SECCOMP_RET_ALLOW);
        lyn_answer(LYN_REFUSE);
        /* abort() */
        lyn_rule(LYN_IS, SYS_tgkill, 0, 4);
        lyn_load(LYN_LOW(0));
        lyn_rule(LYN_IS, (uint32_t)getpid(), 0, 1);
        lyn_answer(SECCOMP_RET_ALLOW);
        lyn_answer(LYN_REFUSE);
        lyn_rule(LYN_IS, SYS_fcntl, 0, 5);
        lyn_load(LYN_LOW(1));
        lyn_rule(LYN_IS, F_GETFD, 2, 0);
        lyn_rule(LYN_IS, F_SETFD, 1, 0);
        lyn_rule(LYN_IS, F_GETFL, 0, 1);
        lyn_answer(SECCOMP_RET_ALLOW);
        /* (the number was replaced by the argument: from here on it is another call or a refusal) */
        lyn_load(offsetof(struct seccomp_data, nr));
        lyn_only_reading(SYS_openat, 2);
#if defined(__x86_64__)
        lyn_only_reading(SYS_open, 1);
#endif
        lyn_answer(LYN_REFUSE);
    }
    struct sock_fprog all = {.len = lyn_n, .filter = lyn_rules};
    if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) != 0) return lyn_why("prctl", strerror(errno));
    long rc = syscall(SYS_seccomp, SECCOMP_SET_MODE_FILTER, SECCOMP_FILTER_FLAG_TSYNC, &all);
    if (rc == 0) return caml_copy_string("");
    return lyn_why("seccomp", rc > 0 ? "a thread has another filter" : strerror(errno));
}
#else
#if !defined(__APPLE__)
CAMLprim value lyn_system(value unit) { (void)unit; return caml_copy_string("other"); }
#endif
CAMLprim value lyn_has_landlock(value unit) { (void)unit; return lyn_why("Landlock", "it is Linux's"); }
CAMLprim value lyn_landlock(value v_paths) { (void)v_paths; return lyn_why("Landlock", "it is Linux's"); }
CAMLprim value lyn_seccomp(value v_draws) { (void)v_draws; return lyn_why("seccomp", "it is Linux's"); }
#endif
