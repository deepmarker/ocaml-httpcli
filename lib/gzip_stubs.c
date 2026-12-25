/* Streaming gzip (RFC 1952) over Bigstring buffers, straight on libz.

   camlzip's Zlib has no gzip wrapper (windowBits 31) and works on bytes, so
   a gzip codec on it would mean a header/CRC state machine in OCaml and a
   copy per chunk. Here zlib reads and writes the caller's buffers in place.

   Both calls return [(consumed, written)] like the other httpcli codecs. */

#include <stdlib.h>
#include <string.h>
#include <zlib.h>

#include <caml/alloc.h>
#include <caml/bigarray.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

typedef struct {
  z_stream zs;
  int deflating;
  int live;  /* zlib state allocated */
  /* place of inflate in its input */
  enum { EMPTY, IN_MEMBER, AFTER_MEMBER, DONE } at;
} gz_t;

#define Gz_val(v) (*((gz_t **)Data_custom_val(v)))

static void gz_release(gz_t *g) {
  if (g == NULL || !g->live) return;
  if (g->deflating) deflateEnd(&g->zs); else inflateEnd(&g->zs);
  g->live = 0;
}

static void gz_finalize(value v) {
  gz_t *g = Gz_val(v);
  gz_release(g);
  free(g);
  Gz_val(v) = NULL;
}

static struct custom_operations gz_ops = {
  "httpcli.gzip", gz_finalize, custom_compare_default, custom_hash_default,
  custom_serialize_default, custom_deserialize_default,
  custom_compare_ext_default, custom_fixed_length_default
};

/* What zlib allocates, from zconf.h: this is what keeping an unused [gz_t]
   costs, and the GC is told. */
#define DEFLATE_MEMORY ((1 << (15 + 2)) + (1 << (8 + 9)))
#define INFLATE_MEMORY ((1 << 15) + 7 * 1024)

static value gz_alloc(int deflating, int level) {
  gz_t *g = calloc(1, sizeof *g);
  int rc;
  value v;
  if (g == NULL) caml_raise_out_of_memory();
  g->deflating = deflating;
  /* 15 + 16: 32 KiB window, gzip wrapper */
  rc = deflating ? deflateInit2(&g->zs, level, Z_DEFLATED, 15 + 16, 8,
                                Z_DEFAULT_STRATEGY)
                 : inflateInit2(&g->zs, 15 + 16);
  if (rc != Z_OK) { free(g); caml_failwith("gzip: zlib init failed"); }
  g->live = 1;
  v = caml_alloc_custom_mem(&gz_ops, sizeof(gz_t *),
                            deflating ? DEFLATE_MEMORY : INFLATE_MEMORY);
  Gz_val(v) = g;
  return v;
}

CAMLprim value httpcli_gzip_deflate_create(value level) {
  return gz_alloc(1, Int_val(level));
}

CAMLprim value httpcli_gzip_inflate_create(value unit) {
  (void)unit;
  return gz_alloc(0, 0);
}

CAMLprim value httpcli_gzip_free(value ctx) {
  gz_release(Gz_val(ctx));
  return Val_unit;
}

static gz_t *gz_get(value ctx) {
  gz_t *g = Gz_val(ctx);
  if (g == NULL || !g->live) caml_invalid_argument("gzip: context freed");
  return g;
}

static value pair(long a, long b) {
  CAMLparam0();
  CAMLlocal1(r);
  r = caml_alloc_tuple(2);
  Store_field(r, 0, Val_long(a));
  Store_field(r, 1, Val_long(b));
  CAMLreturn(r);
}

/* flush: 0 none, 1 sync, 2 finish. For finish and sync, the first component
   is 1 while more output is pending (call again), 0 once complete. */
CAMLprim value httpcli_gzip_deflate(value ctx, value inbuf, value inpos,
                                    value inlen, value outbuf, value outpos,
                                    value outlen, value flush) {
  gz_t *g = gz_get(ctx);
  int fl = Int_val(flush) == 0 ? Z_NO_FLUSH
         : Int_val(flush) == 1 ? Z_SYNC_FLUSH : Z_FINISH;
  uInt avail_in = (uInt)Long_val(inlen), avail_out = (uInt)Long_val(outlen);
  int rc;
  g->zs.next_in = (Bytef *)Caml_ba_data_val(inbuf) + Long_val(inpos);
  g->zs.avail_in = avail_in;
  g->zs.next_out = (Bytef *)Caml_ba_data_val(outbuf) + Long_val(outpos);
  g->zs.avail_out = avail_out;
  rc = deflate(&g->zs, fl);
  if (rc != Z_OK && rc != Z_STREAM_END && rc != Z_BUF_ERROR)
    caml_failwith("gzip: deflate failed");
  if (fl == Z_NO_FLUSH)
    return pair(avail_in - g->zs.avail_in, avail_out - g->zs.avail_out);
  /* more to come when the output buffer filled up before zlib was done */
  return pair(rc == Z_STREAM_END ? 0 : (g->zs.avail_out == 0 ? 1 : 0),
              avail_out - g->zs.avail_out);
}

CAMLprim value httpcli_gzip_inflate(value ctx, value inbuf, value inpos,
                                    value inlen, value outbuf, value outpos,
                                    value outlen) {
  gz_t *g = gz_get(ctx);
  uInt avail_in = (uInt)Long_val(inlen), avail_out = (uInt)Long_val(outlen);
  int rc;
  if (g->at == EMPTY && avail_in > 0) g->at = IN_MEMBER;
  if (g->at == AFTER_MEMBER && avail_in > 0) {
    /* RFC 1952 section 2.2: members follow one another. Anything else after a
       member, typically zero padding, is ignored. */
    if (((Bytef *)Caml_ba_data_val(inbuf))[Long_val(inpos)] != 0x1f)
      g->at = DONE;
    else if (inflateReset(&g->zs) != Z_OK)
      caml_failwith("gzip: zlib reset failed");
    else
      g->at = IN_MEMBER;
  }
  if (g->at != IN_MEMBER) return pair(avail_in, 0);
  g->zs.next_in = (Bytef *)Caml_ba_data_val(inbuf) + Long_val(inpos);
  g->zs.avail_in = avail_in;
  g->zs.next_out = (Bytef *)Caml_ba_data_val(outbuf) + Long_val(outpos);
  g->zs.avail_out = avail_out;
  rc = inflate(&g->zs, Z_NO_FLUSH);
  if (rc == Z_STREAM_END)
    g->at = AFTER_MEMBER;
  else if (rc != Z_OK && rc != Z_BUF_ERROR)
    caml_failwith(g->zs.msg ? g->zs.msg : "gzip: corrupt data");
  return pair(avail_in - g->zs.avail_in, avail_out - g->zs.avail_out);
}

CAMLprim value httpcli_gzip_inflate_finished(value ctx) {
  return Val_bool(gz_get(ctx)->at != IN_MEMBER);
}

CAMLprim value httpcli_gzip_inflate_bytecode(value *argv, int argc) {
  (void)argc;
  return httpcli_gzip_inflate(argv[0], argv[1], argv[2], argv[3], argv[4],
                              argv[5], argv[6]);
}

CAMLprim value httpcli_gzip_deflate_bytecode(value *argv, int argc) {
  (void)argc;
  return httpcli_gzip_deflate(argv[0], argv[1], argv[2], argv[3], argv[4],
                              argv[5], argv[6], argv[7]);
}
