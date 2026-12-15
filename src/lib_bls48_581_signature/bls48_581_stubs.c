/*****************************************************************************/
/*                                                                           */
/* SPDX-License-Identifier: MIT                                              */
/* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      */
/*                                                                           */
/*****************************************************************************/

/* OCaml bindings to the BLS48-581 arithmetic of MIRACL Core.

   Arrangement: public keys in G1 (curve over Fp), signatures in G2 (sextic
   twist over Fp8), like the MinPk variant of BLS12-381 in Octez.

   Every point crossing the OCaml boundary is in compressed form, in the
   "ZCash" format generalised to BLS48-581 (draft-irtf-cfrg-pairing-friendly-
   curves, appendix C):

   - G1: 73 bytes, the big-endian x coordinate. G2: 584 bytes, the eight Fp
     coefficients of x, each big-endian on 73 bytes, highest tower coefficient
     first (MIRACL's FP8_toBytes order).
   - The top three bits of the first byte are flags, free because p has 581
     bits: 0x80 = compressed (always set), 0x40 = point at infinity (all other
     bits zero), 0x20 = y is the lexicographically larger root (MIRACL's
     [islarger]).
   - Decoding is strict: every coefficient must be canonical (< p), the
     infinity encoding is unique, and the point must be on the curve. Every
     point has exactly one encoding.

   Scalars (secret keys, weights) cross the boundary as 65-byte little-endian
   integers, already reduced modulo r by the caller. r has 518 bits.

   Hashing to G2 follows RFC 9380 with expand_message_xmd(SHA-512), two Fp8
   field elements of eight 105-byte chunks each, the Shallue-van de Woestijne
   map (BLS48-581 has no isogeny that would allow simplified SWU on the twist)
   and MIRACL's fast cofactor clearing. RFC 9380 defines no BLS48-581 suite:
   this one is ours, see the library's README. */

#include <limits.h>
#include <string.h>

#include "caml/alloc.h"
#include "caml/fail.h"
#include "caml/memory.h"
#include "caml/mlvalues.h"
#include "caml/signals.h"

#include "ecp8_BLS48581.h"
#include "ecp_BLS48581.h"
#include "pair8_BLS48581.h"

#define FP_BYTES MODBYTES_584_60       /* 73 */
#define G1_BYTES FP_BYTES              /* 73 */
#define G2_BYTES (8 * FP_BYTES)        /* 584 */
#define SCALAR_BYTES 65                /* r < 2^518 */
#define HASH_BYTES 64                  /* SHA-512 */
#define HTF_L 105                      /* ceil((581 + 256) / 8) */
#define HTF_FP8_COUNT 2                /* hash_to_curve, random oracle */
#define HTF_BYTES (HTF_FP8_COUNT * 8 * HTF_L)
#define KEYGEN_L 98                    /* ceil(3 * 518 / 16) */
#define MAX_KEY_INFO 512

#define FLAG_COMPRESSED 0x80
#define FLAG_INFINITY 0x40
#define FLAG_LARGER 0x20
#define FLAG_MASK 0xe0

/* Status codes, mirrored in bls48_581_signature.ml. */
#define OK 0
#define BAD_ENCODING 1
#define NOT_IN_SUBGROUP 2

/* --------------------------------------------------------------------- */
/* Field elements                                                         */
/* --------------------------------------------------------------------- */

/* [fp_of_bytes_canonical x b] reads 73 big-endian bytes into [x], failing if
   the integer is not smaller than p. */
static int fp_of_bytes_canonical(FP_BLS48581 *x, const unsigned char *b) {
  BIG_584_60 v, p;
  BIG_584_60_fromBytes(v, (char *)b);
  BIG_584_60_rcopy(p, Modulus_BLS48581);
  if (BIG_584_60_comp(v, p) >= 0) return 0;
  FP_BLS48581_nres(x, v);
  return 1;
}

static int fp8_of_bytes_canonical(FP8_BLS48581 *x, const unsigned char *b) {
  /* Same layout as FP8_BLS48581_fromBytes: b = (b.b.b, b.b.a, b.a.b, b.a.a,
     a.b.b, a.b.a, a.a.b, a.a.a), each 73 bytes. */
  FP_BLS48581 c[8];
  FP2_BLS48581 c2[4];
  FP4_BLS48581 c4[2];
  int i;
  for (i = 0; i < 8; i++)
    if (!fp_of_bytes_canonical(&c[i], b + i * FP_BYTES)) return 0;
  /* FP2 (a, b) has b first in the byte layout. */
  for (i = 0; i < 4; i++) FP2_BLS48581_from_FPs(&c2[i], &c[2 * i + 1], &c[2 * i]);
  for (i = 0; i < 2; i++)
    FP4_BLS48581_from_FP2s(&c4[i], &c2[2 * i + 1], &c2[2 * i]);
  FP8_BLS48581_from_FP4s(x, &c4[1], &c4[0]);
  return 1;
}

static int all_zero(const unsigned char *b, int len) {
  unsigned char acc = 0;
  int i;
  for (i = 0; i < len; i++) acc |= b[i];
  return acc == 0;
}

/* Buffers which held a secret (key, HKDF output) are cleared with [wipe]
   before they go out of scope. */
/* [wipe b len] clears [len] bytes at [b] in a way the compiler does not
   remove as a dead store. */
static void wipe(void *b, size_t len) {
  volatile unsigned char *p = (volatile unsigned char *)b;
  while (len--) *p++ = 0;
}

/* --------------------------------------------------------------------- */
/* Point (de)compression                                                  */
/* --------------------------------------------------------------------- */

static void g1_compress(unsigned char *out, ECP_BLS48581 *P) {
  BIG_584_60 x, y;
  if (ECP_BLS48581_isinf(P)) {
    memset(out, 0, G1_BYTES);
    out[0] = FLAG_COMPRESSED | FLAG_INFINITY;
    return;
  }
  ECP_BLS48581_affine(P);
  ECP_BLS48581_get(x, y, P);
  BIG_584_60_toBytes((char *)out, x);
  out[0] |= FLAG_COMPRESSED;
  if (FP_BLS48581_islarger(&(P->y)) == 1) out[0] |= FLAG_LARGER;
}

/* Decodes a G1 point, on the curve but not necessarily in the subgroup. */
static int g1_decompress(ECP_BLS48581 *P, const unsigned char *in) {
  unsigned char buf[G1_BYTES];
  unsigned char flags = in[0] & FLAG_MASK;
  BIG_584_60 x, p;
  if (!(flags & FLAG_COMPRESSED)) return 0;
  if (flags & FLAG_INFINITY) {
    if (flags != (FLAG_COMPRESSED | FLAG_INFINITY)) return 0;
    if ((in[0] & ~FLAG_MASK) != 0 || !all_zero(in + 1, G1_BYTES - 1)) return 0;
    ECP_BLS48581_inf(P);
    return 1;
  }
  memcpy(buf, in, G1_BYTES);
  buf[0] &= ~FLAG_MASK;
  BIG_584_60_fromBytes(x, (char *)buf);
  BIG_584_60_rcopy(p, Modulus_BLS48581);
  if (BIG_584_60_comp(x, p) >= 0) return 0;
  if (!ECP_BLS48581_setx(P, x, 0)) return 0;
  {
    int larger = (flags & FLAG_LARGER) ? 1 : 0;
    if ((FP_BLS48581_islarger(&(P->y)) == 1) != larger) ECP_BLS48581_neg(P);
  }
  /* Every point has one encoding: re-encode and compare, which rejects
     non-canonical flags. A point with y = 0, for which both values of the
     "larger" flag would give the same point, never gets here: the three
     such points (x a cube root of -1, since p = 1 mod 3) have order 2, and
     [ECP_setx] rejects them, as it takes y^2 = 0 for a non-residue. */
  {
    unsigned char check[G1_BYTES];
    g1_compress(check, P);
    if (memcmp(check, in, G1_BYTES) != 0) return 0;
  }
  return 1;
}

static void g2_compress(unsigned char *out, ECP8_BLS48581 *Q) {
  FP8_BLS48581 x, y;
  if (ECP8_BLS48581_isinf(Q)) {
    memset(out, 0, G2_BYTES);
    out[0] = FLAG_COMPRESSED | FLAG_INFINITY;
    return;
  }
  ECP8_BLS48581_get(&x, &y, Q);
  FP8_BLS48581_toBytes((char *)out, &x);
  out[0] |= FLAG_COMPRESSED;
  if (FP8_BLS48581_islarger(&y) == 1) out[0] |= FLAG_LARGER;
}

/* Decodes a G2 point, on the twist but not necessarily in the subgroup. */
static int g2_decompress(ECP8_BLS48581 *Q, const unsigned char *in) {
  unsigned char buf[G2_BYTES];
  unsigned char flags = in[0] & FLAG_MASK;
  FP8_BLS48581 x, qx, qy;
  if (!(flags & FLAG_COMPRESSED)) return 0;
  if (flags & FLAG_INFINITY) {
    if (flags != (FLAG_COMPRESSED | FLAG_INFINITY)) return 0;
    if ((in[0] & ~FLAG_MASK) != 0 || !all_zero(in + 1, G2_BYTES - 1)) return 0;
    ECP8_BLS48581_inf(Q);
    return 1;
  }
  memcpy(buf, in, G2_BYTES);
  buf[0] &= ~FLAG_MASK;
  if (!fp8_of_bytes_canonical(&x, buf)) return 0;
  if (!ECP8_BLS48581_setx(Q, &x, 0)) return 0;
  ECP8_BLS48581_get(&qx, &qy, Q);
  {
    int larger = (flags & FLAG_LARGER) ? 1 : 0;
    if ((FP8_BLS48581_islarger(&qy) == 1) != larger) ECP8_BLS48581_neg(Q);
  }
  {
    unsigned char check[G2_BYTES];
    g2_compress(check, Q);
    if (memcmp(check, in, G2_BYTES) != 0) return 0;
  }
  return 1;
}

/* The point at infinity is in every subgroup. MIRACL's member tests return 0
   for it, so it is handled here. */
static int g1_in_subgroup(ECP_BLS48581 *P) {
  return ECP_BLS48581_isinf(P) || PAIR_BLS48581_G1member(P);
}

static int g2_in_subgroup(ECP8_BLS48581 *Q) {
  return ECP8_BLS48581_isinf(Q) || PAIR_BLS48581_G2member(Q);
}

/* [g1_load P b subgroup_check] decodes the G1_BYTES bytes at [b]. */
static int g1_load(ECP_BLS48581 *P, const unsigned char *b, int subgroup_check) {
  if (!g1_decompress(P, b)) return BAD_ENCODING;
  if (subgroup_check && !g1_in_subgroup(P)) return NOT_IN_SUBGROUP;
  return OK;
}

/* [g2_load Q b subgroup_check] decodes the G2_BYTES bytes at [b]. */
static int g2_load(ECP8_BLS48581 *Q, const unsigned char *b, int subgroup_check) {
  if (!g2_decompress(Q, b)) return BAD_ENCODING;
  if (subgroup_check && !g2_in_subgroup(Q)) return NOT_IN_SUBGROUP;
  return OK;
}

/* --------------------------------------------------------------------- */
/* Scalars                                                                */
/* --------------------------------------------------------------------- */

/* [scalar_of_le s b] reads 65 little-endian bytes. The caller guarantees the
   value is reduced modulo r. */
static void scalar_of_le(BIG_584_60 s, const unsigned char *b) {
  char be[SCALAR_BYTES];
  int i;
  for (i = 0; i < SCALAR_BYTES; i++) be[i] = b[SCALAR_BYTES - 1 - i];
  BIG_584_60_fromBytesLen(s, be, SCALAR_BYTES);
  wipe(be, sizeof(be));
}

static void scalar_to_le(unsigned char *b, BIG_584_60 s) {
  char be[FP_BYTES];
  int i;
  /* BIG_toBytes writes MODBYTES (73) bytes; s < r < 2^518 so the 8 leading
     bytes are zero. */
  BIG_584_60_toBytes(be, s);
  for (i = 0; i < SCALAR_BYTES; i++) b[i] = be[FP_BYTES - 1 - i];
  wipe(be, sizeof(be));
}

/* --------------------------------------------------------------------- */
/* Hashing to G2                                                          */
/* --------------------------------------------------------------------- */

static void hash_to_g2(ECP8_BLS48581 *Q, const unsigned char *msg, int msg_len,
                       const unsigned char *dst, int dst_len) {
  char okm_buf[HTF_BYTES + HASH_BYTES];
  octet OKM = {0, sizeof(okm_buf), okm_buf};
  octet M = {msg_len, msg_len, (char *)msg};
  octet DST = {dst_len, dst_len, (char *)dst};
  BIG_584_60 q, w;
  DBIG_584_60 dx;
  FP_BLS48581 u[8];
  FP2_BLS48581 u2[4];
  FP4_BLS48581 u4[2];
  FP8_BLS48581 e[HTF_FP8_COUNT];
  ECP8_BLS48581 Q1;
  int i, j, nbq;

  BIG_584_60_rcopy(q, Modulus_BLS48581);
  nbq = BIG_584_60_nbits(q);
  XMD_Expand(MC_SHA2, HASH_BYTES, &OKM, HTF_BYTES, &DST, &M);

  /* RFC 9380, hash_to_field: element i, coefficient j is
     OS2IP(okm[L * (j + i * m) : L * (j + 1 + i * m)]) mod p, and the
     coefficient of index j multiplies the j-th element of the basis
     (1, i, v, iv, w, iw, vw, ivw) of Fp8 = Fp4[w] = Fp2[v][w] = Fp[i][v][w]. */
  for (i = 0; i < HTF_FP8_COUNT; i++) {
    for (j = 0; j < 8; j++) {
      BIG_584_60_dfromBytesLen(dx, &okm_buf[HTF_L * (j + 8 * i)], HTF_L);
      BIG_584_60_ctdmod(w, dx, q, 8 * HTF_L - nbq);
      FP_BLS48581_nres(&u[j], w);
    }
    for (j = 0; j < 4; j++) FP2_BLS48581_from_FPs(&u2[j], &u[2 * j], &u[2 * j + 1]);
    for (j = 0; j < 2; j++)
      FP4_BLS48581_from_FP2s(&u4[j], &u2[2 * j], &u2[2 * j + 1]);
    FP8_BLS48581_from_FP4s(&e[i], &u4[0], &u4[1]);
  }

  ECP8_BLS48581_map2point(Q, &e[0]);
  ECP8_BLS48581_map2point(&Q1, &e[1]);
  ECP8_BLS48581_add(Q, &Q1);
  ECP8_BLS48581_cfp(Q);
  ECP8_BLS48581_affine(Q);
}

/* A hashed message is kept in an uncompressed form internal to this library:
   one byte, 0, then the affine coordinates x and y in the layout of
   FP8_BLS48581_toBytes. Reloading it costs a curve equation check instead of
   the square root of decompression. The point comes from [hash_to_g2] and
   never leaves the library.

   The hash of a message is the identity only with negligible probability, and
   a signature or a check over it would be meaningless (the identity signature
   would verify under any key). The raw form of the identity is therefore a
   first byte 1, which [g2_of_raw] refuses: signing and verifying fail closed
   on it, and so they do on any corrupted raw form. */
#define G2_RAW_BYTES (1 + 2 * G2_BYTES)

static void g2_to_raw(unsigned char *out, ECP8_BLS48581 *Q) {
  FP8_BLS48581 x, y;
  memset(out, 0, G2_RAW_BYTES);
  if (ECP8_BLS48581_isinf(Q)) {
    out[0] = 1;
    return;
  }
  ECP8_BLS48581_get(&x, &y, Q);
  FP8_BLS48581_toBytes((char *)out + 1, &x);
  FP8_BLS48581_toBytes((char *)out + 1 + G2_BYTES, &y);
}

/* Fails if the G2_RAW_BYTES bytes at [in] are not the raw form of a point of
   the twist other than the identity. */
static int g2_of_raw(ECP8_BLS48581 *Q, const unsigned char *in) {
  FP8_BLS48581 x, y;
  if (in[0] != 0) return 0;
  if (!fp8_of_bytes_canonical(&x, in + 1)) return 0;
  if (!fp8_of_bytes_canonical(&y, in + 1 + G2_BYTES)) return 0;
  return ECP8_BLS48581_set(Q, &x, &y);
}

/* [checked_length v what] is the length of the bytes [v], which MIRACL's
   octets and this file hold in an [int].
   @raise Invalid_argument if it does not fit, with a margin for the bytes
   the callers append. */
#define LENGTH_MARGIN 1024

static int checked_length(value v, const char *what) {
  mlsize_t len = caml_string_length(v);
  if (len > (mlsize_t)(INT_MAX / 2 - LENGTH_MARGIN)) caml_invalid_argument(what);
  return (int)len;
}

/* [copy_bytes_array buf arr width] copies the elements of the OCaml array of
   bytes [arr] to [buf], [width] bytes each, and returns how many of them,
   from the first, have that length: the elements after the first one of
   another length are not copied. */
static int copy_bytes_array(unsigned char *buf, value arr, int width) {
  int n = Wosize_val(arr);
  int i;
  for (i = 0; i < n; i++) {
    value v = Field(arr, i);
    if (caml_string_length(v) != (mlsize_t)width) return i;
    memcpy(buf + (size_t)i * width, Bytes_val(v), width);
  }
  return n;
}

/* --------------------------------------------------------------------- */
/* OCaml entry points                                                     */
/* --------------------------------------------------------------------- */

CAMLprim value caml_bls48_581_order_stubs(value out) {
  CAMLparam1(out);
  BIG_584_60 r;
  BIG_584_60_rcopy(r, CURVE_Order_BLS48581);
  scalar_to_le(Bytes_val(out), r);
  CAMLreturn(Val_unit);
}

/* The long computations (decoding with a subgroup check, hashing to G2,
   scalar multiplications, pairings) run without the OCaml runtime lock, so
   that other threads and domains are not stopped: the entry points copy their
   inputs into C buffers, release the lock, compute, and take it back to write
   their outputs. The derivation of a public key and KeyGen keep the lock: they
   take under a millisecond. */

CAMLprim value caml_bls48_581_g1_check_stubs(value point, value subgroup_check) {
  CAMLparam2(point, subgroup_check);
  unsigned char buf[G1_BYTES];
  int sc = Bool_val(subgroup_check), rc;
  ECP_BLS48581 P;
  if (caml_string_length(point) != G1_BYTES) CAMLreturn(Val_int(BAD_ENCODING));
  memcpy(buf, Bytes_val(point), G1_BYTES);
  caml_enter_blocking_section();
  rc = g1_load(&P, buf, sc);
  caml_leave_blocking_section();
  CAMLreturn(Val_int(rc));
}

CAMLprim value caml_bls48_581_g2_check_stubs(value point, value subgroup_check) {
  CAMLparam2(point, subgroup_check);
  unsigned char buf[G2_BYTES];
  int sc = Bool_val(subgroup_check), rc;
  ECP8_BLS48581 Q;
  if (caml_string_length(point) != G2_BYTES) CAMLreturn(Val_int(BAD_ENCODING));
  memcpy(buf, Bytes_val(point), G2_BYTES);
  caml_enter_blocking_section();
  rc = g2_load(&Q, buf, sc);
  caml_leave_blocking_section();
  CAMLreturn(Val_int(rc));
}

CAMLprim value caml_bls48_581_g1_generator_stubs(value out) {
  CAMLparam1(out);
  ECP_BLS48581 G;
  ECP_BLS48581_generator(&G);
  g1_compress(Bytes_val(out), &G);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_bls48_581_g2_generator_stubs(value out) {
  CAMLparam1(out);
  ECP8_BLS48581 G;
  ECP8_BLS48581_generator(&G);
  g2_compress(Bytes_val(out), &G);
  CAMLreturn(Val_unit);
}

/* [keygen out ikm key_info]: KeyGen of draft-irtf-cfrg-bls-signature-05,
   section 2.3, with SHA-512 as hash function and L = 98. The caller checks
   that ikm has at least 32 bytes and key_info at most MAX_KEY_INFO. */
CAMLprim value caml_bls48_581_keygen_stubs(value out, value ikm, value key_info) {
  CAMLparam3(out, ikm, key_info);
  int ikm_len = checked_length(ikm, "keygen: ikm too long");
  int info_len = checked_length(key_info, "keygen: key_info too long");
  char salt_buf[HASH_BYTES];
  char prk_buf[HASH_BYTES];
  char okm_buf[KEYGEN_L];
  char info_buf[MAX_KEY_INFO + 2];
  char *ikm_buf;
  octet SALT = {0, sizeof(salt_buf), salt_buf};
  octet PRK = {0, sizeof(prk_buf), prk_buf};
  octet OKM = {0, sizeof(okm_buf), okm_buf};
  octet INFO = {0, sizeof(info_buf), info_buf};
  octet IKM;
  BIG_584_60 r, sk;
  DBIG_584_60 dx;

  if (info_len > MAX_KEY_INFO) caml_invalid_argument("keygen: key_info too long");
  ikm_buf = caml_stat_alloc(ikm_len + 1);
  memcpy(ikm_buf, Bytes_val(ikm), ikm_len);
  ikm_buf[ikm_len] = 0; /* IKM || I2OSP(0, 1) */
  IKM.len = ikm_len + 1;
  IKM.max = ikm_len + 1;
  IKM.val = ikm_buf;

  memcpy(info_buf, Bytes_val(key_info), info_len);
  info_buf[info_len] = (KEYGEN_L >> 8) & 0xff; /* key_info || I2OSP(L, 2) */
  info_buf[info_len + 1] = KEYGEN_L & 0xff;
  INFO.len = info_len + 2;

  BIG_584_60_rcopy(r, CURVE_Order_BLS48581);
  OCT_jstring(&SALT, (char *)"BLS-SIG-KEYGEN-SALT-");
  do {
    char h_buf[HASH_BYTES];
    octet H = {0, sizeof(h_buf), h_buf};
    SPhash(MC_SHA2, HASH_BYTES, &H, &SALT); /* salt = H(salt) */
    OCT_copy(&SALT, &H);
    HKDF_Extract(MC_SHA2, HASH_BYTES, &PRK, &SALT, &IKM);
    HKDF_Expand(MC_SHA2, HASH_BYTES, &OKM, KEYGEN_L, &PRK, &INFO);
    BIG_584_60_dfromBytesLen(dx, OKM.val, KEYGEN_L);
    BIG_584_60_ctdmod(sk, dx, r, 8 * KEYGEN_L - BIG_584_60_nbits(r));
  } while (BIG_584_60_iszilch(sk));

  scalar_to_le(Bytes_val(out), sk);
  wipe(ikm_buf, ikm_len + 1);
  caml_stat_free(ikm_buf);
  wipe(prk_buf, sizeof(prk_buf));
  wipe(okm_buf, sizeof(okm_buf));
  wipe(dx, sizeof(dx));
  wipe(sk, sizeof(sk));
  CAMLreturn(Val_unit);
}

/* [poly_eval out coefficients x] is sum_i coefficients.(i) * x^i mod r, by
   Horner's rule. Used to share a secret key. */
CAMLprim value caml_bls48_581_poly_eval_stubs(value out, value coefficients, value x) {
  CAMLparam3(out, coefficients, x);
  int n = Wosize_val(coefficients);
  BIG_584_60 r, acc, c, bx;
  int i;
  BIG_584_60_rcopy(r, CURVE_Order_BLS48581);
  BIG_584_60_zero(acc);
  BIG_584_60_zero(bx);
  BIG_584_60_inc(bx, Int_val(x));
  BIG_584_60_mod(bx, r);
  for (i = n - 1; i >= 0; i--) {
    BIG_584_60_modmul(acc, acc, bx, r);
    scalar_of_le(c, Bytes_val(Field(coefficients, i)));
    BIG_584_60_modadd(acc, acc, c, r);
  }
  scalar_to_le(Bytes_val(out), acc);
  wipe(acc, sizeof(acc));
  wipe(c, sizeof(c));
  CAMLreturn(Val_unit);
}

CAMLprim value caml_bls48_581_sk_to_pk_stubs(value out, value sk) {
  CAMLparam2(out, sk);
  ECP_BLS48581 G;
  BIG_584_60 s;
  ECP_BLS48581_generator(&G);
  scalar_of_le(s, Bytes_val(sk));
  PAIR_BLS48581_G1mul(&G, s);
  g1_compress(Bytes_val(out), &G);
  wipe(s, sizeof(s));
  CAMLreturn(Val_unit);
}

/* [hash_to_g2_into out msg dst raw] hashes [msg] to G2 without the runtime
   lock, and writes the point to [*out], compressed or in raw form. [out] is
   the address of a registered root of the caller: a collection while the lock
   is released may move the output, and only the root is updated. */
static void hash_to_g2_into(value *out, value msg, value dst, int raw) {
  int msg_len = checked_length(msg, "hash_to_g2: message too long");
  int dst_len = checked_length(dst, "hash_to_g2: dst too long");
  unsigned char *buf = caml_stat_alloc((size_t)msg_len + dst_len + 1);
  unsigned char res[G2_RAW_BYTES];
  ECP8_BLS48581 Q;
  memcpy(buf, Bytes_val(msg), msg_len);
  memcpy(buf + msg_len, Bytes_val(dst), dst_len);
  caml_enter_blocking_section();
  hash_to_g2(&Q, buf, msg_len, buf + msg_len, dst_len);
  if (raw)
    g2_to_raw(res, &Q);
  else
    g2_compress(res, &Q);
  caml_leave_blocking_section();
  memcpy(Bytes_val(*out), res, raw ? G2_RAW_BYTES : G2_BYTES);
  caml_stat_free(buf);
}

CAMLprim value caml_bls48_581_hash_to_g2_stubs(value out, value msg, value dst) {
  CAMLparam3(out, msg, dst);
  hash_to_g2_into(&out, msg, dst, 0);
  CAMLreturn(Val_unit);
}

/* [hash_to_g2_raw out msg dst]: [out] receives the raw form of the hash. */
CAMLprim value caml_bls48_581_hash_to_g2_raw_stubs(value out, value msg,
                                                   value dst) {
  CAMLparam3(out, msg, dst);
  hash_to_g2_into(&out, msg, dst, 1);
  CAMLreturn(Val_unit);
}

/* [sign out sk h] signs the hashed message [h], in raw form. Returns false,
   leaving [out] untouched, if [h] does not decode. */
CAMLprim value caml_bls48_581_sign_stubs(value out, value sk, value h) {
  CAMLparam3(out, sk, h);
  unsigned char h_buf[G2_RAW_BYTES];
  unsigned char sk_buf[SCALAR_BYTES];
  unsigned char res[G2_BYTES];
  ECP8_BLS48581 Q;
  BIG_584_60 s;
  int ok;
  if (caml_string_length(h) != G2_RAW_BYTES) CAMLreturn(Val_false);
  memcpy(h_buf, Bytes_val(h), G2_RAW_BYTES);
  memcpy(sk_buf, Bytes_val(sk), SCALAR_BYTES);
  caml_enter_blocking_section();
  ok = g2_of_raw(&Q, h_buf);
  if (ok) {
    scalar_of_le(s, sk_buf);
    PAIR_BLS48581_G2mul(&Q, s);
    g2_compress(res, &Q);
    wipe(s, sizeof(s));
  }
  wipe(sk_buf, sizeof(sk_buf));
  caml_leave_blocking_section();
  if (ok) memcpy(Bytes_val(out), res, G2_BYTES);
  CAMLreturn(Val_bool(ok));
}

/* [core_aggregate_verify pks hs signature] checks
     e(G1, signature) = prod_i e(pk_i, h_i),
   where h_i is H(msg_i), in raw form,
   i.e. CoreAggregateVerify of the BLS draft (CoreVerify when n = 1). Every
   public key must decode, be in G1 and not be the identity (KeyValidate); the
   signature must decode and be in G2. Returns false on any failure. */
CAMLprim value caml_bls48_581_core_aggregate_verify_stubs(value pks, value hs,
                                                          value signature) {
  CAMLparam3(pks, hs, signature);
  int n = Wosize_val(pks);
  int i, ok = 1;
  unsigned char sig_buf[G2_BYTES];
  unsigned char *pk_buf, *h_buf;
  ECP8_BLS48581 S, H;
  ECP_BLS48581 P, G;
  FP48_BLS48581 v;
  FP48_BLS48581 *acc;

  if (n == 0 || n != (int)Wosize_val(hs)) CAMLreturn(Val_false);
  if (caml_string_length(signature) != G2_BYTES) CAMLreturn(Val_false);
  memcpy(sig_buf, Bytes_val(signature), G2_BYTES);
  /* One allocation, so that nothing leaks if it raises Out_of_memory. The
     accumulator comes first, for its alignment. */
  acc = caml_stat_alloc(ATE_BITS_BLS48581 * sizeof(FP48_BLS48581) +
                        (size_t)n * (G1_BYTES + G2_RAW_BYTES));
  pk_buf = (unsigned char *)(acc + ATE_BITS_BLS48581);
  h_buf = pk_buf + (size_t)n * G1_BYTES;
  if (copy_bytes_array(pk_buf, pks, G1_BYTES) != n ||
      copy_bytes_array(h_buf, hs, G2_RAW_BYTES) != n)
    ok = 0;

  caml_enter_blocking_section();
  if (ok && g2_load(&S, sig_buf, 1) != OK) ok = 0;
  if (ok) {
    PAIR_BLS48581_initmp(acc);
    /* e(S, -G1): PAIR_another skips pairs whose G1 point is at infinity but
       not those whose G2 point is, hence the guard. */
    if (!ECP8_BLS48581_isinf(&S)) {
      ECP_BLS48581_generator(&G);
      ECP_BLS48581_neg(&G);
      PAIR_BLS48581_another(acc, &S, &G);
    }
  }
  for (i = 0; i < n && ok; i++) {
    if (g1_load(&P, pk_buf + (size_t)i * G1_BYTES, 1) != OK ||
        ECP_BLS48581_isinf(&P) ||
        !g2_of_raw(&H, h_buf + (size_t)i * G2_RAW_BYTES)) {
      ok = 0;
      break;
    }
    /* [g2_of_raw] never loads the identity. Checked again here, as the
       identity would make the check fail open. */
    if (ECP8_BLS48581_isinf(&H)) {
      ok = 0;
      break;
    }
    PAIR_BLS48581_another(acc, &H, &P);
  }
  if (ok) {
    PAIR_BLS48581_miller(&v, acc);
    PAIR_BLS48581_fexp(&v);
    ok = FP48_BLS48581_isunity(&v);
  }
  caml_leave_blocking_section();

  caml_stat_free(acc);
  CAMLreturn(Val_bool(ok));
}

/* [pairing_check g1s g2s] checks prod_i e(g1s.(i), g2s.(i)) = 1. Points are
   checked to be in their subgroup. Raises nothing, returns false on any
   decoding failure. */
CAMLprim value caml_bls48_581_pairing_check_stubs(value g1s, value g2s) {
  CAMLparam2(g1s, g2s);
  int n = Wosize_val(g1s);
  int i, ok = 1;
  unsigned char *g1_buf, *g2_buf;
  ECP_BLS48581 P;
  ECP8_BLS48581 Q;
  FP48_BLS48581 v;
  FP48_BLS48581 *acc;

  if (n != (int)Wosize_val(g2s)) CAMLreturn(Val_false);
  acc = caml_stat_alloc(ATE_BITS_BLS48581 * sizeof(FP48_BLS48581) +
                        (size_t)n * (G1_BYTES + G2_BYTES));
  g1_buf = (unsigned char *)(acc + ATE_BITS_BLS48581);
  g2_buf = g1_buf + (size_t)n * G1_BYTES;
  if (copy_bytes_array(g1_buf, g1s, G1_BYTES) != n ||
      copy_bytes_array(g2_buf, g2s, G2_BYTES) != n)
    ok = 0;

  caml_enter_blocking_section();
  if (ok) PAIR_BLS48581_initmp(acc);
  for (i = 0; i < n && ok; i++) {
    if (g1_load(&P, g1_buf + (size_t)i * G1_BYTES, 1) != OK ||
        g2_load(&Q, g2_buf + (size_t)i * G2_BYTES, 1) != OK) {
      ok = 0;
      break;
    }
    if (!ECP_BLS48581_isinf(&P) && !ECP8_BLS48581_isinf(&Q))
      PAIR_BLS48581_another(acc, &Q, &P);
  }
  if (ok) {
    PAIR_BLS48581_miller(&v, acc);
    PAIR_BLS48581_fexp(&v);
    ok = FP48_BLS48581_isunity(&v);
  }
  caml_leave_blocking_section();

  caml_stat_free(acc);
  CAMLreturn(Val_bool(ok));
}

/* [g1_aggregate out points scalars subgroup_check] writes
   sum_i scalars.(i) * points.(i) to [out], or sum_i points.(i) when
   [scalars] is empty. Returns a status code: that of the first point which
   fails to load, in order. */
CAMLprim value caml_bls48_581_g1_aggregate_stubs(value out, value points,
                                                 value scalars,
                                                 value subgroup_check) {
  CAMLparam4(out, points, scalars, subgroup_check);
  int n = Wosize_val(points);
  int weighted = Wosize_val(scalars) > 0;
  int sc = Bool_val(subgroup_check);
  int i, rc = OK, n_copied;
  unsigned char res[G1_BYTES];
  unsigned char *p_buf, *s_buf;
  ECP_BLS48581 acc, P;
  BIG_584_60 s;

  if (weighted && (int)Wosize_val(scalars) != n) CAMLreturn(Val_int(BAD_ENCODING));
  p_buf = caml_stat_alloc((size_t)n * (G1_BYTES + SCALAR_BYTES) + 1);
  s_buf = p_buf + (size_t)n * G1_BYTES;
  /* One allocation for both buffers, so that nothing leaks if it raises. A
     point of another length fails to load where it is, after the points
     before it. The caller makes the scalars: one of another length is a
     bug, refused rather than read. */
  n_copied = copy_bytes_array(p_buf, points, G1_BYTES);
  if (weighted && copy_bytes_array(s_buf, scalars, SCALAR_BYTES) != n) {
    caml_stat_free(p_buf);
    CAMLreturn(Val_int(BAD_ENCODING));
  }

  caml_enter_blocking_section();
  ECP_BLS48581_inf(&acc);
  for (i = 0; i < n_copied; i++) {
    rc = g1_load(&P, p_buf + (size_t)i * G1_BYTES, sc);
    if (rc != OK) break;
    if (weighted) {
      scalar_of_le(s, s_buf + (size_t)i * SCALAR_BYTES);
      if (sc)
        PAIR_BLS48581_G1mul(&P, s);
      else
        /* GLV assumes the point is in the subgroup. */
        ECP_BLS48581_mul(&P, s);
    }
    ECP_BLS48581_add(&acc, &P);
  }
  if (rc == OK && n_copied != n) rc = BAD_ENCODING;
  if (rc == OK) g1_compress(res, &acc);
  caml_leave_blocking_section();

  caml_stat_free(p_buf);
  if (rc == OK) memcpy(Bytes_val(out), res, G1_BYTES);
  CAMLreturn(Val_int(rc));
}

CAMLprim value caml_bls48_581_g2_aggregate_stubs(value out, value points,
                                                 value scalars,
                                                 value subgroup_check) {
  CAMLparam4(out, points, scalars, subgroup_check);
  int n = Wosize_val(points);
  int weighted = Wosize_val(scalars) > 0;
  int sc = Bool_val(subgroup_check);
  int i, rc = OK, n_copied;
  unsigned char res[G2_BYTES];
  unsigned char *p_buf, *s_buf;
  ECP8_BLS48581 acc, Q;
  BIG_584_60 s;

  if (weighted && (int)Wosize_val(scalars) != n) CAMLreturn(Val_int(BAD_ENCODING));
  p_buf = caml_stat_alloc((size_t)n * (G2_BYTES + SCALAR_BYTES) + 1);
  s_buf = p_buf + (size_t)n * G2_BYTES;
  n_copied = copy_bytes_array(p_buf, points, G2_BYTES);
  if (weighted && copy_bytes_array(s_buf, scalars, SCALAR_BYTES) != n) {
    caml_stat_free(p_buf);
    CAMLreturn(Val_int(BAD_ENCODING));
  }

  caml_enter_blocking_section();
  ECP8_BLS48581_inf(&acc);
  for (i = 0; i < n_copied; i++) {
    rc = g2_load(&Q, p_buf + (size_t)i * G2_BYTES, sc);
    if (rc != OK) break;
    if (weighted) {
      scalar_of_le(s, s_buf + (size_t)i * SCALAR_BYTES);
      if (sc)
        PAIR_BLS48581_G2mul(&Q, s);
      else
        /* GLS assumes the point is in the subgroup. */
        ECP8_BLS48581_mul(&Q, s);
    }
    ECP8_BLS48581_add(&acc, &Q);
  }
  if (rc == OK && n_copied != n) rc = BAD_ENCODING;
  if (rc == OK) g2_compress(res, &acc);
  caml_leave_blocking_section();

  caml_stat_free(p_buf);
  if (rc == OK) memcpy(Bytes_val(out), res, G2_BYTES);
  CAMLreturn(Val_int(rc));
}

/* [expand_message_xmd out msg dst]: RFC 9380 expand_message_xmd with
   SHA-512, Bytes.length out bytes. For tests against the RFC vectors. */
CAMLprim value caml_bls48_581_expand_message_xmd_stubs(value out, value msg,
                                                       value dst) {
  CAMLparam3(out, msg, dst);
  mlsize_t out_len = caml_string_length(out);
  int len = out_len > 255 * HASH_BYTES ? 0 : (int)out_len;
  int msg_len = checked_length(msg, "expand_message_xmd: message too long");
  int dst_len = checked_length(dst, "expand_message_xmd: dst too long");
  /* XMD_Expand produces whole SHA-512 blocks before truncating. */
  int cap = ((len + HASH_BYTES - 1) / HASH_BYTES) * HASH_BYTES;
  char *buf;
  octet OKM, M, DST;
  if (len <= 0 || len > 255 * HASH_BYTES)
    caml_invalid_argument("expand_message_xmd: invalid length");
  buf = caml_stat_alloc(cap);
  OKM.len = 0;
  OKM.max = cap;
  OKM.val = buf;
  M.len = msg_len;
  M.max = msg_len;
  M.val = (char *)Bytes_val(msg);
  DST.len = dst_len;
  DST.max = dst_len;
  DST.val = (char *)Bytes_val(dst);
  XMD_Expand(MC_SHA2, HASH_BYTES, &OKM, len, &DST, &M);
  memcpy(Bytes_val(out), buf, len);
  caml_stat_free(buf);
  CAMLreturn(Val_unit);
}
