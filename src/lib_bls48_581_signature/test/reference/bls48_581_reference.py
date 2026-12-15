#!/usr/bin/env python3
#
# SPDX-License-Identifier: MIT
# SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>
#
# Independent reference implementation of the BLS48-581 ciphersuite of
# octez-libs.bls48-581-signature (see ../../README.md), written from the
# specifications only:
#
# - the curve, tower, twist and generators of
#   draft-irtf-cfrg-pairing-friendly-curves, section 4.4.3;
# - expand_message_xmd, hash_to_field, the Shallue-van de Woestijne map and
#   sgn0 of RFC 9380;
# - KeyGen and the BLS schemes of draft-irtf-cfrg-bls-signature-05;
# - the Budroni-Pintore cofactor clearing for BLS48 G2, with the endomorphism
#   psi rebuilt from the untwist and the p-power Frobenius.
#
# It shares no code and no constant with MIRACL Core beyond the curve
# parameter u. It is slow and not constant time: it only produces test vectors.
#
# Usage: python3 -I bls48_581_reference.py <output.ml>
#   writes the vectors as an OCaml module, after checking itself against the
#   RFC 9380 expand_message_xmd(SHA-512) vectors and checking a signature with
#   a pairing (reduced Tate pairing) computed here.

import hashlib
import hmac
import sys

# ---------------------------------------------------------------------------
# Parameters (draft-irtf-cfrg-pairing-friendly-curves, BLS48_581)
# ---------------------------------------------------------------------------

U = -1 + 2**7 - 2**10 - 2**30 - 2**32
P = ((U - 1) ** 2 * (U**16 - U**8 + 1)) // 3 + U
R = U**16 - U**8 + 1

assert P.bit_length() == 581 and R.bit_length() == 518

DRAFT_P = int(
    "1280f73ff3476f313824e31d47012a0056e84f8d122131bb3be6c0f1f3975444"
    "a48ae43af6e082acd9cd30394f4736daf68367a5513170ee0a578fdf721a4a48ac"
    "3edc154e6565912b",
    16,
)
DRAFT_R = int(
    "2386f8a925e2885e233a9ccc1615c0d6c635387a3f0b3cbe003fad6bc972c2e6"
    "e741969d34c4c92016a85c7cd0562303c4ccbe599467c24da118a5fe6fcd671c01",
    16,
)
assert P == DRAFT_P and R == DRAFT_R

G1X = int(
    "02af59b7ac340f2baf2b73df1e93f860de3f257e0e86868cf61abdbaedffb9f7"
    "544550546a9df6f9645847665d859236ebdbc57db368b11786cb74da5d3a1e6d8c"
    "3bce8732315af640",
    16,
)
G1Y = int(
    "0cefda44f6531f91f86b3a2d1fb398a488a553c9efeb8a52e991279dd41b720e"
    "f7bb7beffb98aee53e80f678584c3ef22f487f77c2876d1b2e35f37aef7b926b57"
    "6dbb5de3e2587a70",
    16,
)

# x'_0 .. x'_7 and y'_0 .. y'_7 of the G2 generator, in the basis
# (1, u, v, uv, w, uw, vw, uvw).
G2X = [
    "05d615d9a7871e4a38237fa45a2775debabbefc70344dbccb7de64db3a2ef156c46ff79baad1a8c42281a63ca0612f400503004d80491f510317b79766322154dec34fd0b4ace8bfab",
    "07c4973ece2258512069b0e86abc07e8b22bb6d980e1623e9526f6da12307f4e1c3943a00abfedf16214a76affa62504f0c3c7630d979630ffd75556a01afa143f1669b36676b47c57",
    "01fccc70198f1334e1b2ea1853ad83bc73a8a6ca9ae237ca7a6d6957ccbab5ab6860161c1dbd19242ffae766f0d2a6d55f028cbdfbb879d5fea8ef4cded6b3f0b46488156ca55a3e6a",
    "0be2218c25ceb6185c78d8012954d4bfe8f5985ac62f3e5821b7b92a393f8be0cc218a95f63e1c776e6ec143b1b279b9468c31c5257c200ca52310b8cb4e80bc3f09a7033cbb7feafe",
    "038b91c600b35913a3c598e4caa9dd63007c675d0b1642b5675ff0e7c5805386699981f9e48199d5ac10b2ef492ae589274fad55fc1889aa80c65b5f746c9d4cbb739c3a1c53f8cce5",
    "0c96c7797eb0738603f1311e4ecda088f7b8f35dcef0977a3d1a58677bb037418181df63835d28997eb57b40b9c0b15dd7595a9f177612f097fc7960910fce3370f2004d914a3c093a",
    "0b9b7951c6061ee3f0197a498908aee660dea41b39d13852b6db908ba2c0b7a449cef11f293b13ced0fd0caa5efcf3432aad1cbe4324c22d63334b5b0e205c3354e41607e60750e057",
    "0827d5c22fb2bdec5282624c4f4aaa2b1e5d7a9defaf47b5211cf741719728a7f9f8cfca93f29cff364a7190b7e2b0d4585479bd6aebf9fc44e56af2fc9e97c3f84e19da00fbc6ae34",
]
G2Y = [
    "00eb53356c375b5dfa497216452f3024b918b4238059a577e6f3b39ebfc435faab0906235afa27748d90f7336d8ae5163c1599abf77eea6d659045012ab12c0ff323edd3fe4d2d7971",
    "0284dc75979e0ff144da6531815fcadc2b75a422ba325e6fba01d72964732fcbf3afb096b243b1f192c5c3d1892ab24e1dd212fa097d760e2e588b423525ffc7b111471db936cd5665",
    "0b36a201dd008523e421efb70367669ef2c2fc5030216d5b119d3a480d370514475f7d5c99d0e90411515536ca3295e5e2f0c1d35d51a652269cbc7c46fc3b8fde68332a526a2a8474",
    "0aec25a4621edc0688223fbbd478762b1c2cded3360dcee23dd8b0e710e122d2742c89b224333fa40dced2817742770ba10d67bda503ee5e578fb3d8b8a1e5337316213da92841589d",
    "0d209d5a223a9c46916503fa5a88325a2554dc541b43dd93b5a959805f1129857ed85c77fa238cdce8a1e2ca4e512b64f59f430135945d137b08857fdddfcf7a43f47831f982e50137",
    "07d0d03745736b7a513d339d5ad537b90421ad66eb16722b589d82e2055ab7504fa83420e8c270841f6824f47c180d139e3aafc198caa72b679da59ed8226cf3a594eedc58cf90bee4",
    "0896767811be65ea25c2d05dfdd17af8a006f364fc0841b064155f14e4c819a6df98f425ae3a2864f22c1fab8c74b2618b5bb40fa639f53dccc9e884017d9aa62b3d41faeafeb23986",
    "035e2524ff89029d393a5c07e84f981b5e068f1406be8e50c87549b6ef8eca9a9533a3f8e69c31e97e1ad0333ec719205417300d8c4ab33f748e5ac66e84069c55d667ffcb732718b6",
]

# ---------------------------------------------------------------------------
# Field arithmetic
#
# Fp8 = Fp[w] / (w^8 + 2 w^4 + 2) and Fp48 = Fp[s] / (s^48 + 2 s^24 + 2):
# the draft's tower u^2 = -1, v^2 = -u - 1, w^2 = -v, z^3 = w, s^2 = z
# flattened (u = -w^4 - 1, v = -w^2, w = s^6).
# Elements are lists of coefficients, lowest degree first.
# ---------------------------------------------------------------------------


def inv_p(a):
    return pow(a, P - 2, P)


class Poly:
    """Fp[t] / (t^n + 2 t^(n/2) + 2)."""

    def __init__(self, n):
        self.n = n
        self.h = n // 2

    def zero(self):
        return [0] * self.n

    def one(self):
        return [1] + [0] * (self.n - 1)

    def const(self, c):
        return [c % P] + [0] * (self.n - 1)

    def add(self, a, b):
        return [(x + y) % P for x, y in zip(a, b)]

    def sub(self, a, b):
        return [(x - y) % P for x, y in zip(a, b)]

    def neg(self, a):
        return [(-x) % P for x in a]

    def scal(self, c, a):
        return [(c * x) % P for x in a]

    def reduce(self, c):
        # t^n = -2 t^h - 2
        n, h = self.n, self.h
        for i in range(len(c) - 1, n - 1, -1):
            x = c[i]
            if x:
                c[i] = 0
                c[i - n + h] -= 2 * x
                c[i - n] -= 2 * x
        return [x % P for x in c[:n]]

    def mul(self, a, b):
        n = self.n
        c = [0] * (2 * n - 1)
        for i, x in enumerate(a):
            if x:
                for j, y in enumerate(b):
                    c[i + j] += x * y
        return self.reduce(c)

    def sqr(self, a):
        return self.mul(a, a)

    def pow(self, a, e):
        res = self.one()
        for bit in bin(e)[2:]:
            res = self.sqr(res)
            if bit == "1":
                res = self.mul(res, a)
        return res

    def is_zero(self, a):
        return all(x == 0 for x in a)

    def inv(self, a):
        # Extended Euclid in Fp[t], modulo t^n + 2 t^h + 2.
        def trim(f):
            while f and f[-1] == 0:
                f.pop()
            return f

        def pdivmod(f, g):
            f = f[:]
            q = [0] * max(len(f) - len(g) + 1, 1)
            ig = inv_p(g[-1])
            while len(trim(f)) >= len(g):
                d = len(f) - len(g)
                c = f[-1] * ig % P
                q[d] = c
                for i, y in enumerate(g):
                    f[i + d] = (f[i + d] - c * y) % P
            return q, f

        def pmul(f, g):
            if not f or not g:
                return []
            c = [0] * (len(f) + len(g) - 1)
            for i, x in enumerate(f):
                for j, y in enumerate(g):
                    c[i + j] = (c[i + j] + x * y) % P
            return c

        def psub(f, g):
            m = max(len(f), len(g))
            f = f + [0] * (m - len(f))
            g = g + [0] * (m - len(g))
            return trim([(x - y) % P for x, y in zip(f, g)])

        m = [2] + [0] * (self.h - 1) + [2] + [0] * (self.h - 1) + [1]
        r0, r1 = m, trim(a[:])
        s0, s1 = [], [1]
        assert r1, "inverse of zero"
        while len(r1) > 1:
            q, rem = pdivmod(r0, r1)
            r0, r1 = r1, trim(rem)
            s0, s1 = s1, psub(s0, pmul(q, s1))
        c = inv_p(r1[0])
        res = [(x * c) % P for x in s1]
        return res + [0] * (self.n - len(res))


class Fp:
    """Fp, with the interface of Poly; elements are 1-element lists."""

    def zero(self):
        return [0]

    def one(self):
        return [1]

    def const(self, c):
        return [c % P]

    def add(self, a, b):
        return [(a[0] + b[0]) % P]

    def sub(self, a, b):
        return [(a[0] - b[0]) % P]

    def neg(self, a):
        return [(-a[0]) % P]

    def scal(self, c, a):
        return [(c * a[0]) % P]

    def mul(self, a, b):
        return [(a[0] * b[0]) % P]

    def sqr(self, a):
        return self.mul(a, a)

    def inv(self, a):
        return [inv_p(a[0])]

    def is_zero(self, a):
        return a[0] == 0


F8 = Poly(8)
F48 = Poly(48)


def f8_of_basis(a):
    """a0 + a1 u + a2 v + a3 uv + a4 w + a5 uw + a6 vw + a7 uvw."""
    a0, a1, a2, a3, a4, a5, a6, a7 = a
    # u = -w^4 - 1, v = -w^2, uv = w^6 + w^2, uw = -w^5 - w, vw = -w^3,
    # uvw = w^7 + w^3
    return [
        (a0 - a1) % P,
        (a4 - a5) % P,
        (-a2 + a3) % P,
        (-a6 + a7) % P,
        (-a1) % P,
        (-a5) % P,
        a3 % P,
        a7 % P,
    ]


def f8_to_basis(c):
    c0, c1, c2, c3, c4, c5, c6, c7 = c
    a1 = -c4
    a5 = -c5
    a3 = c6
    a7 = c7
    return [
        (c0 + a1) % P,
        a1 % P,
        (a3 - c2) % P,
        a3 % P,
        (c1 + a5) % P,
        a5 % P,
        (a7 - c3) % P,
        a7 % P,
    ]


# Sanity: u^2 = -1, v^2 = -u - 1, w^2 = -v.
_u = f8_of_basis([0, 1, 0, 0, 0, 0, 0, 0])
_v = f8_of_basis([0, 0, 1, 0, 0, 0, 0, 0])
_w = f8_of_basis([0, 0, 0, 0, 1, 0, 0, 0])
assert F8.sqr(_u) == F8.const(-1)
assert F8.sqr(_v) == F8.sub(F8.neg(_u), F8.one())
assert F8.sqr(_w) == F8.neg(_v)

Q8 = P**8


def f8_is_square(a):
    return F8.is_zero(a) or F8.pow(a, (Q8 - 1) // 2) == F8.one()


def _nonresidue():
    c = 1
    while True:
        cand = F8.add(_w, F8.const(c))
        if not f8_is_square(cand):
            return cand
        c += 1


_S = 0
_Q = Q8 - 1
while _Q % 2 == 0:
    _Q //= 2
    _S += 1
_NR = _nonresidue()


def f8_sqrt(a):
    """Tonelli-Shanks in Fp8; a must be a square."""
    if F8.is_zero(a):
        return F8.zero()
    m, c = _S, F8.pow(_NR, _Q)
    t, x = F8.pow(a, _Q), F8.pow(a, (_Q + 1) // 2)
    one = F8.one()
    while t != one:
        i, t2 = 0, t
        while t2 != one:
            t2 = F8.sqr(t2)
            i += 1
        b = c
        for _ in range(m - i - 1):
            b = F8.sqr(b)
        m, c = i, F8.sqr(b)
        t, x = F8.mul(t, c), F8.mul(x, b)
    assert F8.sqr(x) == a
    return x


def sgn0_fp8(a):
    """RFC 9380, section 4.1, for an extension of degree 8: coefficients in
    the basis (1, u, v, uv, w, uw, vw, uvw)."""
    sign, zero = 0, 1
    for x in f8_to_basis(a):
        sign_i = x % 2
        zero_i = 1 if x == 0 else 0
        sign = sign | (zero & sign_i)
        zero = zero & zero_i
    return sign


# ---------------------------------------------------------------------------
# Curves. E: y^2 = x^3 + 1 over Fp, E': y^2 = x^3 - 1/w over Fp8.
# Points are affine (x, y) or None for infinity.
# ---------------------------------------------------------------------------

B_TWIST = F8.neg(F8.inv(_w))


class Curve:
    def __init__(self, field, b):
        self.F, self.b = field, b

    def on_curve(self, pt):
        if pt is None:
            return True
        F = self.F
        x, y = pt
        return F.sqr(y) == F.add(F.mul(F.sqr(x), x), self.b)

    def neg(self, pt):
        return None if pt is None else (pt[0], self.F.neg(pt[1]))

    def add(self, p1, p2):
        F = self.F
        if p1 is None:
            return p2
        if p2 is None:
            return p1
        x1, y1 = p1
        x2, y2 = p2
        if x1 == x2:
            if F.add(y1, y2) == F.zero():
                return None
            lam = F.mul(F.scal(3, F.sqr(x1)), F.inv(F.scal(2, y1)))
        else:
            lam = F.mul(F.sub(y2, y1), F.inv(F.sub(x2, x1)))
        x3 = F.sub(F.sub(F.sqr(lam), x1), x2)
        y3 = F.sub(F.mul(lam, F.sub(x1, x3)), y1)
        return (x3, y3)

    def mul(self, pt, k):
        if k < 0:
            return self.mul(self.neg(pt), -k)
        res = None
        for bit in bin(k)[2:]:
            res = self.add(res, res)
            if bit == "1":
                res = self.add(res, pt)
        return res


E1 = Curve(Fp(), [1])
E2 = Curve(F8, B_TWIST)

G1 = ([G1X], [G1Y])
G2 = (
    f8_of_basis([int(x, 16) for x in G2X]),
    f8_of_basis([int(y, 16) for y in G2Y]),
)
assert E1.on_curve(G1) and E2.on_curve(G2)
assert E1.mul(G1, R) is None
assert E2.mul(G2, R) is None

# ---------------------------------------------------------------------------
# Untwist, Frobenius and psi
# ---------------------------------------------------------------------------


def f8_to_f48(a):
    out = F48.zero()
    for i, x in enumerate(a):
        out[6 * i] = x  # w = s^6
    return out


def f48_to_f8(a):
    assert all(x == 0 for i, x in enumerate(a) if i % 6 != 0), "not in Fp8"
    return [a[6 * i] for i in range(8)]


_s = [0, 1] + [0] * 46
_u48 = f8_to_f48(_u)
LAMBDA = F48.mul(_s, _u48)  # lambda^6 = -w
assert F48.pow(LAMBDA, 6) == F48.neg(f8_to_f48(_w))
L2 = F48.sqr(LAMBDA)
L3 = F48.mul(L2, LAMBDA)
L2_INV = F48.inv(L2)
L3_INV = F48.inv(L3)
assert F48.mul(L2, L2_INV) == F48.one()

E48 = Curve(F48, F48.one())


def untwist(pt):
    if pt is None:
        return None
    x, y = pt
    return (F48.mul(f8_to_f48(x), L2), F48.mul(f8_to_f48(y), L3))


def twist(pt):
    if pt is None:
        return None
    x, y = pt
    return (f48_to_f8(F48.mul(x, L2_INV)), f48_to_f8(F48.mul(y, L3_INV)))


assert E48.on_curve(untwist(G2))

# The p-power Frobenius is Fp-linear: precompute the images of s^i.
_SP = F48.pow(_s, P)
_SP_POWERS = [F48.one()]
for _ in range(47):
    _SP_POWERS.append(F48.mul(_SP_POWERS[-1], _SP))


def frob48(a):
    out = [0] * 48
    for i, x in enumerate(a):
        if x:
            for j, y in enumerate(_SP_POWERS[i]):
                out[j] += x * y
    return [v % P for v in out]


def psi(pt):
    if pt is None:
        return None
    x, y = untwist(pt)
    return twist((frob48(x), frob48(y)))


assert E2.on_curve(psi(G2))

# ---------------------------------------------------------------------------
# RFC 9380
# ---------------------------------------------------------------------------


def expand_message_xmd(msg, dst, len_in_bytes):
    b_in_bytes, s_in_bytes = 64, 128
    if len(dst) > 255:
        dst = hashlib.sha512(b"H2C-OVERSIZE-DST-" + dst).digest()
    ell = -(-len_in_bytes // b_in_bytes)
    assert ell <= 255 and len_in_bytes <= 65535
    dst_prime = dst + bytes([len(dst)])
    z_pad = bytes(s_in_bytes)
    l_i_b_str = len_in_bytes.to_bytes(2, "big")
    b0 = hashlib.sha512(z_pad + msg + l_i_b_str + b"\x00" + dst_prime).digest()
    b = [hashlib.sha512(b0 + b"\x01" + dst_prime).digest()]
    for i in range(2, ell + 1):
        prev = bytes(x ^ y for x, y in zip(b0, b[-1]))
        b.append(hashlib.sha512(prev + bytes([i]) + dst_prime).digest())
    return b"".join(b)[:len_in_bytes]


L_HTF = 105  # ceil((581 + 256) / 8)


def hash_to_field_fp8(msg, dst, count):
    m = 8
    uniform = expand_message_xmd(msg, dst, count * m * L_HTF)
    out = []
    for i in range(count):
        coeffs = []
        for j in range(m):
            off = L_HTF * (j + i * m)
            coeffs.append(int.from_bytes(uniform[off : off + L_HTF], "big") % P)
        out.append(f8_of_basis(coeffs))
    return out


def g_twist(x):
    return F8.add(F8.mul(F8.sqr(x), x), B_TWIST)


# Shallue-van de Woestijne, RFC 9380 section 6.6.1, A = 0, Z = 2.
Z_SVDW = F8.const(2)
assert not F8.is_zero(g_twist(Z_SVDW))
_c1 = g_twist(Z_SVDW)
_c2 = F8.neg(F8.mul(Z_SVDW, F8.inv(F8.const(2))))
_c3 = f8_sqrt(F8.neg(F8.mul(_c1, F8.scal(3, F8.sqr(Z_SVDW)))))
if sgn0_fp8(_c3) == 1:
    _c3 = F8.neg(_c3)
_c4 = F8.neg(F8.mul(F8.scal(4, _c1), F8.inv(F8.scal(3, F8.sqr(Z_SVDW)))))


def inv0(a):
    return F8.zero() if F8.is_zero(a) else F8.inv(a)


def map_to_curve_svdw(u):
    tv1 = F8.mul(F8.sqr(u), _c1)
    tv2 = F8.add(F8.one(), tv1)
    tv1 = F8.sub(F8.one(), tv1)
    tv3 = inv0(F8.mul(tv1, tv2))
    tv4 = F8.mul(F8.mul(F8.mul(u, tv1), tv3), _c3)
    x1 = F8.sub(_c2, tv4)
    e1 = f8_is_square(g_twist(x1))
    x2 = F8.add(_c2, tv4)
    e2 = f8_is_square(g_twist(x2)) and not e1
    x3 = F8.add(F8.mul(F8.sqr(F8.mul(F8.sqr(tv2), tv3)), _c4), Z_SVDW)
    x = x1 if e1 else (x2 if e2 else x3)
    y = f8_sqrt(g_twist(x))
    if sgn0_fp8(u) != sgn0_fp8(y):
        y = F8.neg(y)
    pt = (x, y)
    assert E2.on_curve(pt)
    return pt


def clear_cofactor(q):
    """Budroni-Pintore for BLS48 G2:
    [u^8 - u^7 - 1] Q + sum_{k=1..7} psi^k([u^(8-k) - u^(7-k)] Q)
    + psi^8([2] Q)."""
    uq = [q]
    for _ in range(8):
        uq.append(E2.mul(uq[-1], U))
    res = E2.add(E2.add(uq[8], E2.neg(uq[7])), E2.neg(q))
    for k in range(1, 8):
        t = E2.add(uq[8 - k], E2.neg(uq[7 - k]))
        for _ in range(k):
            t = psi(t)
        res = E2.add(res, t)
    t = E2.add(q, q)
    for _ in range(8):
        t = psi(t)
    return E2.add(res, t)


def hash_to_g2(msg, dst):
    u0, u1 = hash_to_field_fp8(msg, dst, 2)
    q = E2.add(map_to_curve_svdw(u0), map_to_curve_svdw(u1))
    h = clear_cofactor(q)
    assert E2.mul(h, R) is None
    return h


# ---------------------------------------------------------------------------
# Encodings
# ---------------------------------------------------------------------------


def larger_fp(y):
    return y > P - y


def larger_fp8(y):
    """Lexicographic order, highest tower coefficient first."""
    a = f8_to_basis(y)
    for x in reversed(a):
        if x != 0:
            return x > P - x
    return False


def g1_compress(pt):
    if pt is None:
        return bytes([0xC0]) + bytes(72)
    x, y = pt[0][0], pt[1][0]
    b = bytearray(x.to_bytes(73, "big"))
    b[0] |= 0x80
    if larger_fp(y):
        b[0] |= 0x20
    return bytes(b)


def g2_compress(pt):
    if pt is None:
        return bytes([0xC0]) + bytes(583)
    x, y = pt
    a = f8_to_basis(x)
    b = bytearray(b"".join(c.to_bytes(73, "big") for c in reversed(a)))
    b[0] |= 0x80
    if larger_fp8(y):
        b[0] |= 0x20
    return bytes(b)


# ---------------------------------------------------------------------------
# BLS (draft-irtf-cfrg-bls-signature-05)
# ---------------------------------------------------------------------------


def keygen(ikm, key_info=b""):
    assert len(ikm) >= 32
    L = 98  # ceil(3 * 518 / 16)
    salt = b"BLS-SIG-KEYGEN-SALT-"
    sk = 0
    while sk == 0:
        salt = hashlib.sha512(salt).digest()
        prk = hmac.new(salt, ikm + b"\x00", hashlib.sha512).digest()
        okm, t, i = b"", b"", 1
        info = key_info + L.to_bytes(2, "big")
        while len(okm) < L:
            t = hmac.new(prk, t + info + bytes([i]), hashlib.sha512).digest()
            okm += t
            i += 1
        sk = int.from_bytes(okm[:L], "big") % R
    return sk


def sk_to_bytes(sk):
    return sk.to_bytes(65, "little")


def sk_to_pk(sk):
    return E1.mul(G1, sk)


def dst(suffix):
    return ("BLS_SIG_BLS48581G2_XMD:SHA-512_SVDW_RO_%s_" % suffix).encode()


POP_DST = b"BLS_POP_BLS48581G2_XMD:SHA-512_SVDW_RO_POP_"


def core_sign(sk, msg, d):
    return E2.mul(hash_to_g2(msg, d), sk)


# ---------------------------------------------------------------------------
# Reduced Tate pairing, to check one signature independently of MIRACL's
# optimal ate pairing.
# ---------------------------------------------------------------------------


def tate(p1, q2):
    """Reduced Tate pairing e(P, Q) for P in G1 and Q in G2 (untwisted):
    Miller's algorithm for f_{r,P}(Q), numerator and denominator kept
    apart, then the final exponentiation (p^48 - 1) / r."""
    xq, yq = untwist(q2)

    def line(t, s_pt):
        # Line through t and s_pt (tangent if equal) at Q, and the vertical
        # line through t + s_pt.
        x1, y1 = t[0][0], t[1][0]
        x2, y2 = s_pt[0][0], s_pt[1][0]
        if x1 == x2 and (y1 + y2) % P == 0:
            return F48.sub(xq, F48.const(x1)), F48.one(), None
        if x1 == x2:
            lam = 3 * x1 * x1 * inv_p(2 * y1) % P
        else:
            lam = (y2 - y1) * inv_p(x2 - x1) % P
        num = F48.sub(
            F48.sub(yq, F48.const(y1)), F48.scal(lam, F48.sub(xq, F48.const(x1)))
        )
        sum_pt = E1.add(t, s_pt)
        den = F48.sub(xq, F48.const(sum_pt[0][0]))
        return num, den, sum_pt

    fn, fd = F48.one(), F48.one()
    t = p1
    for bit in bin(R)[3:]:
        n, d, t = line(t, t)
        fn = F48.mul(F48.sqr(fn), n)
        fd = F48.mul(F48.sqr(fd), d)
        if bit == "1":
            n, d, t = line(t, p1)
            fn = F48.mul(fn, n)
            fd = F48.mul(fd, d)
    assert t is None
    f = F48.mul(fn, F48.inv(fd))
    # Easy part f^(p^24 - 1) with the Frobenius, then the rest.
    g = f
    for _ in range(24):
        g = frob48(g)
    f = F48.mul(g, F48.inv(f))
    return F48.pow(f, (P**24 + 1) // R)


# ---------------------------------------------------------------------------
# Vectors
# ---------------------------------------------------------------------------

RFC_XMD = [
    # RFC 9380, appendix K.3, DST = QUUX-V01-CS02-with-expander-SHA512-256
    (b"", 0x20, "6b9a7312411d92f921c6f68ca0b6380730a1a4d982c507211a90964c394179ba"),
    (b"abc", 0x20, "0da749f12fbe5483eb066a5f595055679b976e93abe9be6f0f6318bce7aca8dc"),
    (
        b"abcdef0123456789",
        0x20,
        "087e45a86e2939ee8b91100af1583c4938e0f5fc6c9db4b107b83346bc967f58",
    ),
    (
        b"q128_" + b"q" * 128,
        0x20,
        "7336234ee9983902440f6bc35b348352013becd88938d2afec44311caf8356b3",
    ),
    (
        b"a512_" + b"a" * 512,
        0x20,
        "57b5f7e766d5be68a6bfe1768e3c2b7f1228b3e4b3134956dd73a59b954c66f4",
    ),
]
RFC_XMD_DST = b"QUUX-V01-CS02-with-expander-SHA512-256"


def ocaml_string(b):
    return '"' + "".join("\\x%02x" % c for c in b) + '"'


def main():
    out_path = sys.argv[1]
    for msg, n, expected in RFC_XMD:
        assert expand_message_xmd(msg, RFC_XMD_DST, n).hex() == expected
    print("expand_message_xmd: RFC 9380 vectors OK", file=sys.stderr)

    lines = []
    emit = lines.append
    emit("(" + "*" * 77 + ")")
    emit("(*" + " " * 75 + "*)")
    emit("(* SPDX-License-Identifier: MIT" + " " * 46 + "*)")
    emit("(* SPDX-FileCopyrightText: 2026 Nomadic Labs <contact@nomadic-labs.com>      *)")
    emit("(*" + " " * 75 + "*)")
    emit("(" + "*" * 77 + ")")
    emit("")
    emit("(* Generated by reference/bls48_581_reference.py, do not edit. *)")
    emit("")
    emit("(* (dst, msg, compressed hash_to_g2) *)")
    emit("let hash_to_g2 =")
    emit("  [")
    h2c_dst = b"QUUX-V01-CS02-with-BLS48581G2_XMD:SHA-512_SVDW_RO_"
    for msg in [b"", b"abc", b"abcdef0123456789", b"q128_" + b"q" * 128]:
        h = g2_compress(hash_to_g2(msg, h2c_dst))
        emit("    (%s, %s, %s);" % (ocaml_string(h2c_dst), ocaml_string(msg), ocaml_string(h)))
        print("hash_to_g2 %r done" % msg[:8], file=sys.stderr)
    emit("  ]")
    emit("")
    emit("(* (ikm, key_info, sk, pk) *)")
    emit("let keygen =")
    emit("  [")
    keys = []
    for i, (ikm, info) in enumerate(
        [
            (bytes(range(32)), b""),
            (b"Tezos BLS48-581 known answer test - ikm 0001", b""),
            (bytes(range(64)), b"tz8 key info"),
        ]
    ):
        sk = keygen(ikm, info)
        pk = sk_to_pk(sk)
        keys.append((sk, pk))
        emit(
            "    (%s, %s, %s, %s);"
            % (ocaml_string(ikm), ocaml_string(info), ocaml_string(sk_to_bytes(sk)), ocaml_string(g1_compress(pk)))
        )
    emit("  ]")
    emit("")
    emit("(* (scheme, sk, msg, signature); scheme is NUL, AUG, POP or POP_PROOF *)")
    emit("let signatures =")
    emit("  [")
    sk, pk = keys[0]
    pkb = g1_compress(pk)
    msg = b"Tezos tz8"
    sigs = {}
    for scheme, d, m in [
        ("NUL", dst("NUL"), msg),
        ("AUG", dst("AUG"), pkb + msg),
        ("POP", dst("POP"), msg),
        ("POP_PROOF", POP_DST, pkb),
    ]:
        s = core_sign(sk, m, d)
        sigs[scheme] = s
        emit(
            "    (%s, %s, %s, %s);"
            % (ocaml_string(scheme.encode()), ocaml_string(sk_to_bytes(sk)), ocaml_string(msg), ocaml_string(g2_compress(s)))
        )
        print("signature %s done" % scheme, file=sys.stderr)
    emit("  ]")
    emit("")

    # The Basic signature checked with a pairing computed here:
    # e(pk, H(m)) = e(G1, sig), and a wrong signature fails.
    h = hash_to_g2(msg, dst("NUL"))
    lhs = tate(pk, h)
    rhs = tate(G1, sigs["NUL"])
    assert lhs == rhs, "pairing check failed"
    assert lhs != F48.one(), "degenerate pairing"
    assert tate(G1, E2.add(sigs["NUL"], G2)) != lhs
    print("Tate pairing check of the Basic signature OK", file=sys.stderr)

    with open(out_path, "w") as f:
        f.write("\n".join(lines) + "\n")


if __name__ == "__main__":
    main()
