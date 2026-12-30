// Switchblade schema=2 (plugin_abi=1) WebAssembly plugin for GNU pass.
//
// Displays a single top-level "Pass Copy" command in Switchblade Root search.
// Opening it fetches ~/.password-store entries from the local 127.0.0.1 helper,
// renders a host-filtered searchable List view, and triggers `pass -c <entry>`
// on selection.

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifndef PASS_HELPER_URL
#define PASS_HELPER_URL "http://127.0.0.1:18423"
#endif

// ---- Host imports (env) ----

__attribute__((import_module("env"), import_name("plugin_input_read")))
extern uint32_t plugin_input_read(uint8_t *ptr, uint32_t len);

__attribute__((import_module("env"), import_name("plugin_output_write")))
extern void plugin_output_write(const uint8_t *ptr, uint32_t len);

__attribute__((import_module("env"), import_name("plugin_host_call")))
extern uint32_t plugin_host_call(uint32_t op, const uint8_t *ptr, uint32_t len);

__attribute__((import_module("env"), import_name("plugin_host_reply")))
extern uint32_t plugin_host_reply(uint8_t *ptr, uint32_t len);

// ---- ABI constants ----

enum {
  PLUGIN_ABI_VERSION = 1,
  UPDATE_UNCHANGED = 0,
  UPDATE_DIRTY = 1,
  UPDATE_ERROR = 2,
  VIEW_OK = 0,

  OP_HTTP_SEND = 1,
  OP_CLIP_WRITE = 11,
  OP_NOTIFY_TOAST = 30,
  OP_SHELL_CLOSE_PANEL = 41,
};

// ---- Minimal libc helpers (freestanding wasm32) ----

static size_t c_strlen(const char *s) {
  size_t n = 0;
  while (s[n]) n++;
  return n;
}

static bool c_streq(const char *a, size_t alen, const char *b) {
  size_t blen = c_strlen(b);
  if (alen != blen) return false;
  for (size_t i = 0; i < alen; i++) {
    if (a[i] != b[i]) return false;
  }
  return true;
}

static void c_memcpy(uint8_t *dst, const uint8_t *src, size_t n) {
  for (size_t i = 0; i < n; i++) dst[i] = src[i];
}

// ---- Buffers & plugin state ----

#define IO_BUF_CAP (512 * 1024)
#define ENTRIES_BUF_CAP (256 * 1024)
#define MAX_ENTRIES 4096
#define ERR_CAP 512
#define REQ_BUF_CAP 8192

static uint8_t g_in[IO_BUF_CAP];
static uint8_t g_out[IO_BUF_CAP];
static uint8_t g_req[REQ_BUF_CAP];
static uint8_t g_reply[4096];

static char g_entries_buf[ENTRIES_BUF_CAP];
static uint32_t g_entry_off[MAX_ENTRIES];
static uint32_t g_entry_len[MAX_ENTRIES];
static uint32_t g_entry_count = 0;

static bool g_loading = false;
static char g_error[ERR_CAP];
static size_t g_error_len = 0;

static uint64_t g_entries_req_id = 0;
static uint64_t g_copy_req_id = 0;
static char g_copy_entry[512];
static size_t g_copy_entry_len = 0;

// ---- CBOR writer ----

typedef struct {
  uint8_t *buf;
  size_t cap;
  size_t len;
  bool overflow;
} CborWriter;

static void cw_init(CborWriter *w, uint8_t *buf, size_t cap) {
  w->buf = buf;
  w->cap = cap;
  w->len = 0;
  w->overflow = false;
}

static void cw_byte(CborWriter *w, uint8_t b) {
  if (w->len < w->cap) {
    w->buf[w->len++] = b;
  } else {
    w->overflow = true;
  }
}

static void cw_bytes_raw(CborWriter *w, const uint8_t *p, size_t n) {
  if (w->len + n <= w->cap) {
    c_memcpy(w->buf + w->len, p, n);
    w->len += n;
  } else {
    w->overflow = true;
  }
}

static void cw_head(CborWriter *w, uint8_t major, uint64_t val) {
  uint8_t m = (uint8_t)(major << 5);
  if (val < 24) {
    cw_byte(w, (uint8_t)(m | val));
  } else if (val <= 0xFF) {
    cw_byte(w, (uint8_t)(m | 24));
    cw_byte(w, (uint8_t)val);
  } else if (val <= 0xFFFF) {
    cw_byte(w, (uint8_t)(m | 25));
    cw_byte(w, (uint8_t)(val >> 8));
    cw_byte(w, (uint8_t)val);
  } else if (val <= 0xFFFFFFFFULL) {
    cw_byte(w, (uint8_t)(m | 26));
    cw_byte(w, (uint8_t)(val >> 24));
    cw_byte(w, (uint8_t)(val >> 16));
    cw_byte(w, (uint8_t)(val >> 8));
    cw_byte(w, (uint8_t)val);
  } else {
    cw_byte(w, (uint8_t)(m | 27));
    for (int i = 7; i >= 0; i--) cw_byte(w, (uint8_t)(val >> (i * 8)));
  }
}

static void cw_uint(CborWriter *w, uint64_t v) { cw_head(w, 0, v); }
static void cw_bstr(CborWriter *w, const uint8_t *p, size_t n) {
  cw_head(w, 2, n);
  cw_bytes_raw(w, p, n);
}
static void cw_tstrn(CborWriter *w, const char *s, size_t n) {
  cw_head(w, 3, n);
  cw_bytes_raw(w, (const uint8_t *)s, n);
}
static void cw_tstr(CborWriter *w, const char *s) {
  cw_tstrn(w, s, c_strlen(s));
}
static void cw_array(CborWriter *w, size_t n) { cw_head(w, 4, n); }
static void cw_map(CborWriter *w, size_t n) { cw_head(w, 5, n); }
static void cw_bool(CborWriter *w, bool v) { cw_byte(w, v ? 0xF5 : 0xF4); }

// ---- CBOR reader ----

typedef struct {
  const uint8_t *buf;
  size_t len;
  size_t pos;
} CborReader;

static bool cr_head(CborReader *r, uint8_t *major, uint64_t *val) {
  if (r->pos >= r->len) return false;
  uint8_t ib = r->buf[r->pos++];
  *major = ib >> 5;
  uint8_t ai = ib & 0x1F;
  if (ai < 24) {
    *val = ai;
    return true;
  }
  if (ai == 24) {
    if (r->pos + 1 > r->len) return false;
    *val = r->buf[r->pos++];
    return true;
  }
  if (ai == 25) {
    if (r->pos + 2 > r->len) return false;
    *val = ((uint64_t)r->buf[r->pos] << 8) | r->buf[r->pos + 1];
    r->pos += 2;
    return true;
  }
  if (ai == 26) {
    if (r->pos + 4 > r->len) return false;
    *val = ((uint64_t)r->buf[r->pos] << 24) |
           ((uint64_t)r->buf[r->pos + 1] << 16) |
           ((uint64_t)r->buf[r->pos + 2] << 8) | r->buf[r->pos + 3];
    r->pos += 4;
    return true;
  }
  if (ai == 27) {
    if (r->pos + 8 > r->len) return false;
    uint64_t v = 0;
    for (int i = 0; i < 8; i++) v = (v << 8) | r->buf[r->pos++];
    *val = v;
    return true;
  }
  return false;
}

static bool cr_skip(CborReader *r);

static bool cr_skip(CborReader *r) {
  uint8_t major = 0;
  uint64_t val = 0;
  if (!cr_head(r, &major, &val)) return false;
  switch (major) {
    case 0:
    case 1:
    case 7:
      return true;
    case 2:
    case 3:
      if (r->pos + val > r->len) return false;
      r->pos += (size_t)val;
      return true;
    case 4:
      for (uint64_t i = 0; i < val; i++) {
        if (!cr_skip(r)) return false;
      }
      return true;
    case 5:
      for (uint64_t i = 0; i < val; i++) {
        if (!cr_skip(r) || !cr_skip(r)) return false;
      }
      return true;
    case 6:
      return cr_skip(r);
    default:
      return false;
  }
}

static bool cr_read_tstr(CborReader *r, const char **out, size_t *out_len) {
  uint8_t major = 0;
  uint64_t val = 0;
  if (!cr_head(r, &major, &val) || major != 3) return false;
  if (r->pos + val > r->len) return false;
  *out = (const char *)(r->buf + r->pos);
  *out_len = (size_t)val;
  r->pos += (size_t)val;
  return true;
}

static bool cr_read_bstr(CborReader *r, const uint8_t **out, size_t *out_len) {
  uint8_t major = 0;
  uint64_t val = 0;
  if (!cr_head(r, &major, &val) || major != 2) return false;
  if (r->pos + val > r->len) return false;
  *out = r->buf + r->pos;
  *out_len = (size_t)val;
  r->pos += (size_t)val;
  return true;
}

static bool cr_read_uint(CborReader *r, uint64_t *out) {
  uint8_t major = 0;
  uint64_t val = 0;
  if (!cr_head(r, &major, &val) || major != 0) return false;
  *out = val;
  return true;
}

// ---- Host call helpers ----

static void set_error(const char *msg, size_t n) {
  if (n >= ERR_CAP) n = ERR_CAP - 1;
  c_memcpy((uint8_t *)g_error, (const uint8_t *)msg, n);
  g_error[n] = '\0';
  g_error_len = n;
}

static void set_error_cstr(const char *msg) { set_error(msg, c_strlen(msg)); }

static void clear_error(void) {
  g_error_len = 0;
  g_error[0] = '\0';
}

static void send_toast(const char *msg, size_t len) {
  CborWriter w;
  cw_init(&w, g_req, REQ_BUF_CAP);
  cw_map(&w, 1);
  cw_tstr(&w, "m");
  cw_tstrn(&w, msg, len);
  if (w.overflow) return;
  uint32_t rlen = plugin_host_call(OP_NOTIFY_TOAST, w.buf, (uint32_t)w.len);
  if (rlen > 0 && rlen <= sizeof(g_reply)) {
    plugin_host_reply(g_reply, rlen);
  }
}

static void send_clip_write(const char *text, size_t len) {
  CborWriter w;
  cw_init(&w, g_req, REQ_BUF_CAP);
  cw_map(&w, 1);
  cw_tstr(&w, "c");
  cw_map(&w, 1);
  cw_tstr(&w, "t");
  cw_tstrn(&w, text, len);
  if (w.overflow) return;
  uint32_t rlen = plugin_host_call(OP_CLIP_WRITE, w.buf, (uint32_t)w.len);
  if (rlen > 0 && rlen <= sizeof(g_reply)) {
    plugin_host_reply(g_reply, rlen);
  }
}

static void send_close_panel(void) {
  uint32_t rlen = plugin_host_call(OP_SHELL_CLOSE_PANEL, g_req, 0);
  if (rlen > 0 && rlen <= sizeof(g_reply)) {
    plugin_host_reply(g_reply, rlen);
  }
}

// Sends an HTTP request and returns the assigned ReqId, or 0 on error.
static uint64_t send_http(const char *method, const char *url,
                          const uint8_t *body, size_t body_len,
                          uint32_t timeout_ms) {
  CborWriter w;
  cw_init(&w, g_req, REQ_BUF_CAP);

  size_t fields = 2;  // u, h
  bool has_method = !c_streq(method, c_strlen(method), "GET");
  if (has_method) fields++;
  if (body_len > 0) fields++;
  if (timeout_ms != 10000) fields++;

  cw_map(&w, fields);
  if (has_method) {
    cw_tstr(&w, "m");
    cw_tstr(&w, method);
  }
  cw_tstr(&w, "u");
  cw_tstr(&w, url);
  cw_tstr(&w, "h");
  cw_array(&w, 1);
  cw_map(&w, 2);
  cw_tstr(&w, "n");
  cw_tstr(&w, "X-Switchblade-Pass");
  cw_tstr(&w, "v");
  cw_tstr(&w, "1");
  if (body_len > 0) {
    cw_tstr(&w, "b");
    cw_bstr(&w, body, body_len);
  }
  if (timeout_ms != 10000) {
    cw_tstr(&w, "to");
    cw_uint(&w, timeout_ms);
  }
  if (w.overflow) return 0;

  uint32_t rlen = plugin_host_call(OP_HTTP_SEND, w.buf, (uint32_t)w.len);
  if (rlen == 0 || rlen > sizeof(g_reply)) return 0;
  uint32_t got = plugin_host_reply(g_reply, rlen);

  // Parse HostReply: {"t": "req", "i": <u64>} or {"t": "err", "e": {"d": ...}}
  CborReader r = {g_reply, got, 0};
  uint8_t major = 0;
  uint64_t map_len = 0;
  if (!cr_head(&r, &major, &map_len) || major != 5) return 0;

  uint64_t req_id = 0;
  bool is_req = false;
  for (uint64_t i = 0; i < map_len; i++) {
    const char *k = NULL;
    size_t klen = 0;
    if (!cr_read_tstr(&r, &k, &klen)) return 0;
    if (c_streq(k, klen, "t")) {
      const char *v = NULL;
      size_t vlen = 0;
      if (!cr_read_tstr(&r, &v, &vlen)) return 0;
      is_req = c_streq(v, vlen, "req");
    } else if (c_streq(k, klen, "i")) {
      if (!cr_read_uint(&r, &req_id)) return 0;
    } else {
      if (!cr_skip(&r)) return 0;
    }
  }
  return is_req ? req_id : 0;
}

static void start_load_entries(void) {
  g_loading = true;
  clear_error();
  uint64_t id = send_http("GET", PASS_HELPER_URL "/entries", NULL, 0, 10000);
  if (id == 0) {
    g_loading = false;
    set_error_cstr("Could not reach local pass helper (" PASS_HELPER_URL ")");
  } else {
    g_entries_req_id = id;
  }
}

static void parse_entries(const uint8_t *body, size_t len) {
  g_entry_count = 0;
  size_t out_pos = 0;
  size_t i = 0;
  while (i < len && g_entry_count < MAX_ENTRIES) {
    size_t start = i;
    while (i < len && body[i] != '\n' && body[i] != '\r') i++;
    size_t elen = i - start;
    while (i < len && (body[i] == '\n' || body[i] == '\r')) i++;
    if (elen == 0) continue;
    if (out_pos + elen > ENTRIES_BUF_CAP) break;
    c_memcpy((uint8_t *)(g_entries_buf + out_pos), body + start, elen);
    g_entry_off[g_entry_count] = (uint32_t)out_pos;
    g_entry_len[g_entry_count] = (uint32_t)elen;
    g_entry_count++;
    out_pos += elen;
  }
}

// ---- Exported ABI v1 entry points ----

__attribute__((export_name("plugin_abi_version")))
uint32_t plugin_abi_version(void) {
  return PLUGIN_ABI_VERSION;
}

__attribute__((export_name("plugin_init")))
uint64_t plugin_init(uint32_t input_len) {
  if (input_len > 0 && input_len <= IO_BUF_CAP) {
    plugin_input_read(g_in, input_len);
  }
  start_load_entries();
  return 1;
}

static void handle_http_done(CborReader *r, uint64_t map_len) {
  uint64_t req_id = 0;
  bool has_ok = false;
  uint64_t status = 0;
  const uint8_t *body = NULL;
  size_t body_len = 0;
  const char *err_detail = NULL;
  size_t err_detail_len = 0;

  for (uint64_t i = 0; i < map_len; i++) {
    const char *k = NULL;
    size_t klen = 0;
    if (!cr_read_tstr(r, &k, &klen)) return;
    if (c_streq(k, klen, "t")) {
      if (!cr_skip(r)) return;
    } else if (c_streq(k, klen, "i")) {
      if (!cr_read_uint(r, &req_id)) return;
    } else if (c_streq(k, klen, "ok")) {
      uint8_t m = 0;
      uint64_t n = 0;
      if (!cr_head(r, &m, &n) || m != 5) return;
      has_ok = true;
      for (uint64_t j = 0; j < n; j++) {
        const char *rk = NULL;
        size_t rklen = 0;
        if (!cr_read_tstr(r, &rk, &rklen)) return;
        if (c_streq(rk, rklen, "s")) {
          if (!cr_read_uint(r, &status)) return;
        } else if (c_streq(rk, rklen, "b")) {
          if (!cr_read_bstr(r, &body, &body_len)) return;
        } else {
          if (!cr_skip(r)) return;
        }
      }
    } else if (c_streq(k, klen, "err")) {
      uint8_t m = 0;
      uint64_t n = 0;
      if (!cr_head(r, &m, &n) || m != 5) return;
      for (uint64_t j = 0; j < n; j++) {
        const char *ek = NULL;
        size_t eklen = 0;
        if (!cr_read_tstr(r, &ek, &eklen)) return;
        if (c_streq(ek, eklen, "d")) {
          if (!cr_read_tstr(r, &err_detail, &err_detail_len)) return;
        } else {
          if (!cr_skip(r)) return;
        }
      }
    } else {
      if (!cr_skip(r)) return;
    }
  }

  if (req_id == g_entries_req_id && req_id != 0) {
    g_entries_req_id = 0;
    g_loading = false;
    if (!has_ok) {
      if (err_detail_len > 0) {
        set_error(err_detail, err_detail_len);
      } else {
        set_error_cstr("Failed to connect to pass helper (" PASS_HELPER_URL ")");
      }
    } else if (status != 200) {
      if (body_len > 0) {
        set_error((const char *)body, body_len);
      } else {
        set_error_cstr("pass helper returned an error");
      }
    } else {
      clear_error();
      parse_entries(body, body_len);
    }
  } else if (req_id == g_copy_req_id && req_id != 0) {
    g_copy_req_id = 0;
    g_loading = false;
    if (!has_ok) {
      if (err_detail_len > 0) {
        send_toast(err_detail, err_detail_len);
      } else {
        send_toast("Failed to copy password", 23);
      }
    } else if (status != 200) {
      if (body_len > 0) {
        send_toast((const char *)body, body_len);
      } else {
        send_toast("pass -c failed", 14);
      }
    } else {
      if (body_len > 0) {
        send_toast((const char *)body, body_len);
      } else {
        send_toast("Copied password to clipboard", 28);
      }
      send_close_panel();
    }
  }
}

__attribute__((export_name("plugin_update")))
uint32_t plugin_update(uint64_t handle, uint32_t input_len) {
  (void)handle;
  if (input_len == 0 || input_len > IO_BUF_CAP) return UPDATE_UNCHANGED;
  uint32_t got = plugin_input_read(g_in, input_len);

  CborReader r = {g_in, got, 0};
  uint8_t major = 0;
  uint64_t map_len = 0;
  if (!cr_head(&r, &major, &map_len) || major != 5) return UPDATE_UNCHANGED;

  // First pass: find event tag "t", action "i", item "m".
  CborReader scan = r;
  const char *tag = NULL;
  size_t tag_len = 0;
  const char *act_id = NULL;
  size_t act_id_len = 0;
  const char *item_id = NULL;
  size_t item_id_len = 0;

  for (uint64_t i = 0; i < map_len; i++) {
    const char *k = NULL;
    size_t klen = 0;
    if (!cr_read_tstr(&scan, &k, &klen)) return UPDATE_UNCHANGED;
    if (c_streq(k, klen, "t")) {
      if (!cr_read_tstr(&scan, &tag, &tag_len)) return UPDATE_UNCHANGED;
    } else if (c_streq(k, klen, "i")) {
      // "i" is text for Action, uint for HttpDone; skip if non-text.
      CborReader saved = scan;
      if (!cr_read_tstr(&scan, &act_id, &act_id_len)) {
        scan = saved;
        if (!cr_skip(&scan)) return UPDATE_UNCHANGED;
      }
    } else if (c_streq(k, klen, "m")) {
      if (!cr_read_tstr(&scan, &item_id, &item_id_len)) return UPDATE_UNCHANGED;
    } else {
      if (!cr_skip(&scan)) return UPDATE_UNCHANGED;
    }
  }

  if (!tag) return UPDATE_UNCHANGED;

  if (c_streq(tag, tag_len, "hdone")) {
    handle_http_done(&r, map_len);
    return UPDATE_DIRTY;
  }

  if (c_streq(tag, tag_len, "action") && act_id) {
    if (c_streq(act_id, act_id_len, "copy") && item_id && item_id_len > 0) {
      size_t n = item_id_len < sizeof(g_copy_entry) ? item_id_len
                                                    : sizeof(g_copy_entry) - 1;
      c_memcpy((uint8_t *)g_copy_entry, (const uint8_t *)item_id, n);
      g_copy_entry_len = n;
      g_loading = true;
      uint64_t id = send_http("POST", PASS_HELPER_URL "/copy",
                              (const uint8_t *)item_id, item_id_len, 60000);
      if (id == 0) {
        g_loading = false;
        send_toast("Could not reach pass helper", 27);
      } else {
        g_copy_req_id = id;
      }
      return UPDATE_DIRTY;
    }
    if (c_streq(act_id, act_id_len, "copy-name") && item_id &&
        item_id_len > 0) {
      send_clip_write(item_id, item_id_len);
      send_toast("Copied entry name", 17);
      send_close_panel();
      return UPDATE_UNCHANGED;
    }
    if (c_streq(act_id, act_id_len, "reload")) {
      start_load_entries();
      return UPDATE_DIRTY;
    }
  }

  return UPDATE_UNCHANGED;
}

static void write_item_actions(CborWriter *w) {
  cw_array(w, 3);

  // Action 1: Copy Password (pass -c)
  cw_map(w, 3);
  cw_tstr(w, "i");
  cw_tstr(w, "copy");
  cw_tstr(w, "t");
  cw_tstr(w, "Copy Password (pass -c)");
  cw_tstr(w, "ic");
  cw_tstr(w, "doc.on.clipboard");

  // Action 2: Copy Entry Name
  cw_map(w, 4);
  cw_tstr(w, "i");
  cw_tstr(w, "copy-name");
  cw_tstr(w, "t");
  cw_tstr(w, "Copy Entry Name");
  cw_tstr(w, "ic");
  cw_tstr(w, "doc.on.doc");
  cw_tstr(w, "sc");
  cw_tstr(w, "cmd+shift+c");

  // Action 3: Reload Entries
  cw_map(w, 4);
  cw_tstr(w, "i");
  cw_tstr(w, "reload");
  cw_tstr(w, "t");
  cw_tstr(w, "Reload Entries");
  cw_tstr(w, "ic");
  cw_tstr(w, "arrow.clockwise");
  cw_tstr(w, "sc");
  cw_tstr(w, "cmd+r");
}

__attribute__((export_name("plugin_view")))
uint32_t plugin_view(uint64_t handle, uint32_t slot_id) {
  (void)handle;
  (void)slot_id;

  CborWriter w;
  cw_init(&w, g_out, IO_BUF_CAP);

  bool has_items = g_entry_count > 0;
  bool has_empty = !has_items && !g_loading;

  size_t fields = 4;  // t, ph, fm, a
  if (g_loading) fields++;
  if (g_error_len > 0) fields++;
  if (has_items) fields++;
  if (has_empty) fields++;

  cw_map(&w, fields);
  cw_tstr(&w, "t");
  cw_tstr(&w, "list");
  cw_tstr(&w, "ph");
  cw_tstr(&w, "Search pass entries...");
  cw_tstr(&w, "fm");
  cw_tstr(&w, "host");

  if (g_loading) {
    cw_tstr(&w, "ld");
    cw_bool(&w, true);
  }
  if (g_error_len > 0) {
    cw_tstr(&w, "er");
    cw_tstrn(&w, g_error, g_error_len);
  }
  if (has_items) {
    cw_tstr(&w, "sc");
    cw_array(&w, 1);
    cw_map(&w, 1);
    cw_tstr(&w, "it");
    cw_array(&w, g_entry_count);
    for (uint32_t i = 0; i < g_entry_count; i++) {
      const char *name = g_entries_buf + g_entry_off[i];
      size_t nlen = g_entry_len[i];
      cw_map(&w, 5);
      cw_tstr(&w, "i");
      cw_tstrn(&w, name, nlen);
      cw_tstr(&w, "t");
      cw_tstrn(&w, name, nlen);
      cw_tstr(&w, "ic");
      cw_tstr(&w, "key.fill");
      cw_tstr(&w, "tn");
      cw_tstr(&w, "amber");
      cw_tstr(&w, "a");
      write_item_actions(&w);
    }
  }
  if (has_empty) {
    cw_tstr(&w, "em");
    cw_map(&w, 3);
    cw_tstr(&w, "ic");
    cw_tstr(&w, "key.fill");
    cw_tstr(&w, "t");
    cw_tstr(&w, g_error_len > 0 ? "Unable to load pass entries"
                                : "No pass entries found");
    cw_tstr(&w, "m");
    cw_tstrn(&w, g_error_len > 0 ? g_error : "Press Cmd+R to reload",
             g_error_len > 0 ? g_error_len : 21);
  }

  // View-level fallback actions (available even when empty).
  cw_tstr(&w, "a");
  cw_array(&w, 1);
  cw_map(&w, 4);
  cw_tstr(&w, "i");
  cw_tstr(&w, "reload");
  cw_tstr(&w, "t");
  cw_tstr(&w, "Reload Entries");
  cw_tstr(&w, "ic");
  cw_tstr(&w, "arrow.clockwise");
  cw_tstr(&w, "sc");
  cw_tstr(&w, "cmd+r");

  if (!w.overflow) {
    plugin_output_write(w.buf, (uint32_t)w.len);
  }
  return VIEW_OK;
}
