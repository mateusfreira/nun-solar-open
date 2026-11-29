//! RSA PKCS#1 v1.5 encryption with a public key: all the FSolar login needs
//! (the password is sent encrypted with the vendor's public key). A tiny
//! big-integer modexp instead of a full RSA crate.

use rand::RngCore;

/// Little-endian u32 limbs, fixed width.
#[derive(Clone, Debug, PartialEq)]
struct Big(Vec<u32>);

impl Big {
    fn from_be(bytes: &[u8], limbs: usize) -> Big {
        let mut v = vec![0u32; limbs];
        for (i, b) in bytes.iter().rev().enumerate() {
            v[i / 4] |= (*b as u32) << (8 * (i % 4));
        }
        Big(v)
    }
    fn to_be(&self, len: usize) -> Vec<u8> {
        (0..len).rev().map(|i| (self.0.get(i / 4).copied().unwrap_or(0) >> (8 * (i % 4))) as u8).collect()
    }
    fn ge(&self, o: &Big) -> bool {
        for i in (0..self.0.len()).rev() {
            if self.0[i] != o.0[i] {
                return self.0[i] > o.0[i];
            }
        }
        true
    }
    fn sub(&mut self, o: &Big) {
        let mut borrow = 0i64;
        for i in 0..self.0.len() {
            let d = self.0[i] as i64 - o.0[i] as i64 - borrow;
            if d < 0 {
                self.0[i] = (d + (1i64 << 32)) as u32;
                borrow = 1;
            } else {
                self.0[i] = d as u32;
                borrow = 0;
            }
        }
    }
    /// (a + b) mod n, with a, b < n.
    fn add_mod(a: &Big, b: &Big, n: &Big) -> Big {
        let mut out = vec![0u32; a.0.len()];
        let mut carry = 0u64;
        for i in 0..a.0.len() {
            let s = a.0[i] as u64 + b.0[i] as u64 + carry;
            out[i] = s as u32;
            carry = s >> 32;
        }
        let mut r = Big(out);
        if carry > 0 || r.ge(n) {
            r.sub(n);
        }
        r
    }
    fn bit(&self, i: usize) -> bool {
        (self.0[i / 32] >> (i % 32)) & 1 == 1
    }
    fn mul_mod(a: &Big, b: &Big, n: &Big) -> Big {
        let mut acc = Big(vec![0; a.0.len()]);
        for i in (0..a.0.len() * 32).rev() {
            acc = Big::add_mod(&acc, &acc, n);
            if b.bit(i) {
                acc = Big::add_mod(&acc, a, n);
            }
        }
        acc
    }
}

/// `base^exp mod modulus`, all big-endian bytes; the result has the modulus' length.
pub fn modpow(base: &[u8], exp: &[u8], modulus: &[u8]) -> Vec<u8> {
    let limbs = modulus.len().div_ceil(4) + 1;
    let n = Big::from_be(modulus, limbs);
    let mut b = Big::from_be(base, limbs);
    while b.ge(&n) {
        b.sub(&n);
    }
    let e = Big::from_be(exp, exp.len().div_ceil(4).max(1));
    let mut result = Big::from_be(&[1], limbs);
    for i in (0..e.0.len() * 32).rev() {
        result = Big::mul_mod(&result, &result, &n);
        if e.bit(i) {
            result = Big::mul_mod(&result, &b, &n);
        }
    }
    result.to_be(modulus.len())
}

/// RSAES-PKCS1-v1_5 encryption.
pub fn encrypt_pkcs1(modulus: &[u8], exponent: &[u8], msg: &[u8]) -> anyhow::Result<Vec<u8>> {
    let modulus = strip(modulus);
    let k = modulus.len();
    if msg.len() + 11 > k {
        anyhow::bail!("message too long for RSA key");
    }
    let mut em = vec![0u8; k];
    em[1] = 2;
    let ps_len = k - 3 - msg.len();
    let mut rng = rand::thread_rng();
    for b in em[2..2 + ps_len].iter_mut() {
        let mut x = [0u8; 1];
        while x[0] == 0 {
            rng.fill_bytes(&mut x);
        }
        *b = x[0];
    }
    em[2 + ps_len] = 0;
    em[3 + ps_len..].copy_from_slice(msg);
    Ok(modpow(&em, exponent, modulus))
}

fn strip(b: &[u8]) -> &[u8] {
    let i = b.iter().position(|x| *x != 0).unwrap_or(b.len());
    &b[i..]
}

#[cfg(test)]
mod tests {
    use super::*;

    fn unhex(s: &str) -> Vec<u8> {
        let s = s.trim_start_matches("0x");
        let s = if s.len() % 2 == 1 { format!("0{s}") } else { s.to_string() };
        (0..s.len()).step_by(2).map(|i| u8::from_str_radix(&s[i..i + 2], 16).unwrap()).collect()
    }

    #[test]
    fn textbook_modpow() {
        // n = 61·53, e = 17: 65^17 mod 3233 = 2790
        assert_eq!(modpow(&[65], &[17], &3233u16.to_be_bytes()), 2790u16.to_be_bytes().to_vec());
    }

    #[test]
    fn pkcs1_round_trip_with_a_test_key() {
        let n = unhex("7f96a4fe44001b0c8050941b55e5a0fd6060e94b7046861885657f21d0f9ecaf852972551804ea639f25945ba9de55bbbce1fcc82db846fc7fe4fc98893d736c484e7d1d1b80ed48c9246bf638ea8e2496b998f85b6206a184af72dd897689defbc1a7adc8fbfb4f15456dedcd3ae107cd4366d800e1529132591cbcc470727f");
        let d = unhex("5d7b70f463ba781716c4f35f7bf63d98a84f19600ea97d82e5ea51d5e319db53570be11b7bf7ce0ca40492c8fe934ad9bd310f5754385aba92b2a268d8d54f85909426b38b78b3aa1c0eba2f4d0001defa5b90eaca78375f7b5547b8526497a13164cfa2ea166a8a95fae177bb76b74d87b4fb54e1af7f440678a7ce467d05b1");
        let c = encrypt_pkcs1(&n, &[1, 0, 1], b"hunter2").unwrap();
        assert_eq!(c.len(), 128);
        let em = modpow(&c, &d, &n);
        assert_eq!(&em[..2], &[0, 2]);
        let sep = em[2..].iter().position(|b| *b == 0).unwrap() + 2;
        assert!(sep >= 10, "at least 8 padding bytes");
        assert_eq!(&em[sep + 1..], b"hunter2");
        assert_ne!(encrypt_pkcs1(&n, &[1, 0, 1], b"hunter2").unwrap(), c, "random padding");
    }
}
