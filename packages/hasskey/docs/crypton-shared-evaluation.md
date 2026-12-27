# Wrong results from pure functions that call C, seen in crypton

A record of an experiment, kept so that the workaround in `Hasskey.Exclusive` can be judged, repeated and one day removed.

**Date:** 2026-12-27. **Status:** worked around in hasskey 1.1.0.2; the cause appears to be two open GHC bugs (§5).

## 1. Summary

A GHC bug can make a pure function that calls C return a wrong value. With crypton 2.3.0 on GHC 9.14.1, a function such as `hashWith SHA256` can return a wrong value for a correct input. We saw it in two situations:

1. **Shared evaluation.** Several cores evaluate the same unevaluated value at the same time.
2. **Interrupted evaluation.** A thread evaluating the value receives an asynchronous exception (`killThread`, `timeout`), and the value is demanded again later.

SHA-256, SHA-512, HMAC, HKDF, XChaCha20-Poly1305, AES-256-GCM, Ed25519, X25519 and P-256 ECDH were all affected. Ed25519 verification needs no parallelism at all: interrupted once and demanded again, it rejected a valid signature almost every time, even on one core.

Some of the wrong values do not depend on the input. That makes this more than a reliability problem: a key derived this way can be a value that someone else can compute.

Forcing the input first does not help. `unsafePerformIO` around the call does not help enough. Masking asynchronous exceptions and *then* claiming the evaluation gave no wrong value in any run (§4).

## 2. Conditions

| Item | Value |
|---|---|
| Compiler | GHC 9.14.1, `-threaded` |
| Libraries | crypton 2.3.0, ram 0.22.1, bytestring 0.12.2.0, base 4.22 |
| Machine | x86-64 Linux 7.0, 32 logical CPUs |
| Load | Four threads each build unevaluated values; each value is demanded by six computations sparked with `par` |
| "Interrupted" | Additionally, one thread starts each value first and is killed after 0 to 6 `yield`s |
| Counting | A value counts once if any of the six computations sees a wrong result |

Rates vary between runs and with the load on the machine; read them as orders of magnitude. The tables in §3 and §4 are for these versions only; §5 has a shorter check of crypton 2.3.6 and GHC 9.10.3. No other CPU architecture or operating system was measured. A test failure with the same symptom was seen on Linux and Windows CI machines, but it was not traced to this cause there.

## 3. Results without a workaround

`-O0`, 6 cores, interrupted. Input 4,208 bytes unless noted.

| Function | Values | Wrong | Rate | Distinct wrong values |
|---|---:|---:|---:|---:|
| SHA-256 | 100,000 | 89 | 0.09% | 3 |
| SHA-512 | 100,000 | 187 | 0.19% | 110 |
| HMAC-SHA256 | 100,000 | 190 | 0.19% | 26 |
| HKDF-SHA256 | 100,000 | 187 | 0.19% | 33 |
| XChaCha20-Poly1305 | 60,000 | 75 | 0.13% | 13 |
| AES-256-GCM | 60,000 | 59 | 0.10% | 19 |
| Ed25519 key derivation and signing | 60,000 | 2,509 | 4.2% | 188 |
| X25519, 32-byte keys | 60,000 | 2,475 | 4.1% | over 200 |
| P-256 ECDH, 32-byte keys | 60,000 | 2,186 | 3.6% | over 200 |
| Control: `alloca` loop, base only | 240,000 | 0 | 0 | 0 |
| Control: `alloca` loop writing through ram's `unsafeCreate` | 240,000 | 0 | 0 | 0 |

By number of cores (`-O0`):

| Cores | SHA-256, not interrupted (of 400,000) | X25519, interrupted (of 60,000) |
|---:|---:|---:|
| 1 | 0 | 0 |
| 2 | 0 | 283 |
| 4 | 527 | 1,345 |
| 6 | 917 | 2,475 |
| 8 | 810 | 2,664 |

Optimization does not remove it. At `-O1` on 6 cores: SHA-256 not interrupted, 432 of 400,000; X25519 interrupted, 133 of 60,000.

### Ed25519 verification, interrupted once, one reader

| Cores | Values | Interrupted | Valid signature rejected |
|---:|---:|---:|---:|
| 1 | 20,000 | 19,999 | 16,921 |
| 2 | 20,000 | 19,991 | 19,989 |
| 4 | 20,000 | 19,983 | 19,981 |

The key, signature and message were unchanged afterwards, and verifying again from scratch succeeded. At `-O1` on one core the result was the same: 19,990 of 20,000 rejected. With one reader and the same interruptions, signing, X25519 and SHA-256 gave no wrong value. The two situations turned out to be two separate GHC bugs (§5).

In the other direction, a signature over a different message was never accepted: 0 of 240,000 interrupted, 0 of 240,000 not interrupted. That is an observation, not a guarantee.

### What the wrong values are

- **SHA-256** returned these constants for both inputs we tried, among other wrong values:

  | First bytes | Meaning |
  |---|---|
  | `e3b0c44298fc1c14` | The digest of the empty string: the input was lost |
  | `6a09e667bb67ae85` | The initial hash value from FIPS 180-4: nothing was hashed |
  | `69269e485bbb0cd7` | Unexplained |

  Once, a value began with `69269e48` and then differed, as if two results were written over each other.
- **HKDF** returned some identical wrong keys for two different inputs.
- **X25519** returned, among others, all zeros and a copy of an input key.
- **XChaCha20-Poly1305**: mostly a correct ciphertext with a wrong tag. Some ciphertexts were shifted by one 64-byte block, so that the key-stream block reserved for the Poly1305 key had encrypted data.

## 4. Workarounds compared

6 cores, `-O0`. "Interrupted" for SHA-256 and X25519, not interrupted for XChaCha20-Poly1305.

| Evaluation | SHA-256 (of 160,000) | X25519 (of 240,000) | XChaCha20-Poly1305 (of 160,000) |
|---|---:|---:|---:|
| Direct | 139 | 8,600 | 10 |
| `unsafePerformIO (evaluate x)` | 97 | 7,833 | 0 |
| `unsafePerformIO (mask_ (evaluate x))` | 1 | 3 | 0 |
| `unsafeDupablePerformIO (mask_ (noDuplicate >> evaluate x))` | **0** | **0** | 0 |

The last form is `Hasskey.Exclusive.exclusively`. `noDuplicate` makes the thread the only one evaluating the value; `mask_` keeps it from being interrupted before it finishes. In the third form the claim comes first, which leaves a moment in which the thread owns the evaluation but can still be interrupted.

In a separate run, forcing the input before calling `hashWith` left 1,237 wrong values of 400,000, against 1,136 without forcing.

The cost, measured for SHA-256 on one thread at `-O1`, was about 30 ns per call.

## 5. Cause

**The fault appears to be in GHC, not in crypton.** Two open GHC issues describe it:

| Issue | What happens | Matches |
|---|---|---|
| [#27970](https://gitlab.haskell.org/ghc/ghc/-/work_items/27970) | An exception is queued during a `safe` foreign call under a thunk. When the thunk is resumed, the call's return value is read from a register that no longer holds it. | Interrupted evaluation, including the Ed25519 verification |
| [#28077](https://gitlab.haskell.org/ghc/ghc/-/work_items/28077) | Two threads race on nested thunks. The suspended computation of one is picked up by the other while its foreign call is still running. | Shared evaluation |

We match them by symptom and by the tests below; we have not traced crypton's calls inside the RTS.

**Without crypton.** A program using only base and libc fails in the same way, but only with `safe` imports:

| Test (GHC 9.14.1, `-O0`) | `safe` wrong | `unsafe` wrong |
|---|---:|---:|
| `usleep` returning 0, interrupted once, 1 core | 300 of 300 | 0 of 300 |
| `memcmp` of 64 KiB, interrupted and shared, 6 cores | 725 of 40,000 | 0 of 40,000 |
| `memcmp` of 64 KiB, shared, 6 cores | 728 of 120,000 | 0 of 120,000 |
| `memset` and `memcpy` in an `alloca` buffer, interrupted and shared, 6 cores | 178 of 40,000 | 0 of 40,000 |
| `memset` and `memcpy` in an `alloca` buffer, shared, 6 cores | 121 of 120,000 | 0 of 120,000 |

GHC 9.10.3 gave the same picture. With `mask_` inside `unsafePerformIO`, or with the form in §4, the `usleep` test gave no wrong value.

This explains the rest:

- **The controls in §3 never failed** because they make no `safe` foreign call. An earlier `memcmp` test of ours also passed, for the same reason: it used an `unsafe` import. We first read that as evidence against a lost return value, and it was not.
- **Buffers get mixed** because the resumed computation goes on with a buffer that the first thread's foreign call is still using. We simulated two executions of SHA-256 on one context: "initialize between the other's update and its padding" yields the empty digest, and "initialize just before the other's output" yields the initial hash value. We did not find an order that yields `69269e48…`.
- **Any Haskell library is exposed** if it makes `safe` foreign calls under `unsafePerformIO` or `unsafeDupablePerformIO`. Replacing crypton with another binding would not remove the problem by itself.

crypton 2.3.6, the latest version on this date, is affected as well, with GHC 9.14.1 and 9.10.3. We reported it to crypton as [#431](https://github.com/kazu-yamamoto/crypton/issues/431).

## 6. What it means for hasskey

Before 1.1.0.2, hasskey called crypton directly for the BLE advertisement (HKDF, HMAC, AES), the Noise handshake and messages (P-256, SHA-256, HKDF, AES-GCM), the tunnel domain and the WebAuthn hashes.

- **Likely effect:** a ceremony fails although nothing is wrong. Most of these values are computed and used by one thread, so we expect this to be rare. hasskey does run them under `timeout`, but a timeout ends the ceremony, and its values are discarded.
- **Worse in principle:** a transport key that others can compute. We have not seen this happen in hasskey.
- **Accepting a wrong assertion:** not observed. Assertions use P-256 ECDSA, which crypton computes with `Integer` arithmetic apart from the hash.

Every such call in hasskey now goes through `exclusively`. Calls made inside dependencies, such as `tls`, do not.

## 7. Reproducing it

Shared evaluation. Build with `ghc -O0 -threaded -XOverloadedStrings -package crypton Shared.hs` and run with `+RTS -N6`. It prints how many of 400,000 digests were wrong.

```haskell
module Main (main) where

import Control.Concurrent
import Control.Monad
import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteString qualified as B
import GHC.Conc (par)

main :: IO ()
main = do
    let input = B.replicate 4208 120
        good = hashWith SHA256 (B.copy input)
    print good
    counts <- forM [1 .. 4 :: Int] $ \_ -> do
        done <- newEmptyMVar
        _ <- forkIO $ do
            wrong <- forM [1 .. 100000 :: Int] $ \n -> do
                let digest = hashWith SHA256 (B.take (4208 + min 0 n) input)
                    verdict = if digest == good then 0 else 1 :: Int
                    readers = [verdict + 0 * r | r <- [1 .. 6]]
                pure $! min 1 (foldr par (sum readers) readers)
            putMVar done $! sum wrong
        pure done
    total <- sum <$> mapM takeMVar counts
    putStrLn ("wrong: " <> show total)
```

Interrupted verification. Build the same way; one core is enough. It prints how many of 1,000 valid signatures were rejected.

```haskell
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate, finally)
import Control.Monad
import Crypto.Error (throwCryptoError)
import Crypto.PubKey.Ed25519
import Data.ByteString qualified as B

main :: IO ()
main = do
    let secret = throwCryptoError (secretKey (B.replicate 32 107))
        public = toPublic secret
        message = B.replicate 4208 120
        signed = sign secret public message
    print (verify public message signed)
    rejected <- forM [1 .. 1000 :: Int] $ \n -> do
        let valid = verify public (B.take (4208 + min 0 n) message) signed
        started <- newEmptyMVar
        stopped <- newEmptyMVar
        first <- forkIO ((putMVar started () >> void (evaluate valid)) `finally` putMVar stopped ())
        takeMVar started
        killThread first
        takeMVar stopped
        pure (not valid)
    putStrLn ("rejected: " <> show (length (filter id rejected)))
```

Without crypton. Needs only base; run it as `./Min dupable safe`. It prints each result and how often it occurred; every result should be 0.

```haskell
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate, finally, mask_)
import Control.Monad
import Data.List (group, sort)
import Foreign.C.Types
import GHC.IO (noDuplicate, unsafeDupablePerformIO, unsafePerformIO)
import System.Environment

foreign import ccall safe "usleep" sleepSafe :: CUInt -> IO CInt
foreign import ccall unsafe "usleep" sleepUnsafe :: CUInt -> IO CInt

main :: IO ()
main = do
    [how, imp] <- getArgs
    let call = if imp == "safe" then sleepSafe else sleepUnsafe
        run = case how of
            "dupable" -> unsafeDupablePerformIO
            "perform" -> unsafePerformIO
            "perform-mask" -> unsafePerformIO . mask_
            _ -> \io -> unsafeDupablePerformIO (mask_ (noDuplicate >> io))
    results <- forM [1 .. 300 :: Int] $ \n -> do
        let value = run (call (fromIntegral (200 + min 0 n)))   -- usleep returns 0
        started <- newEmptyMVar
        stopped <- newEmptyMVar
        t <- forkIO ((putMVar started () >> void (evaluate value)) `finally` putMVar stopped ())
        takeMVar started
        yield
        killThread t
        takeMVar stopped
        evaluate value
    putStrLn (unwords [how, imp, show [(v, length vs) | vs@(v : _) <- group (sort results)]])
```

`cabal test` runs the shared-evaluation test (`Test.SharedEvaluation`). With `exclusively` replaced by `id`, it failed in 5 of 5 runs; with it in place, it passed in 5 of 5.

A caution for anyone writing such a test: our first version woke its readers through an `MVar`. They started too late to overlap, and it passed with the workaround removed. Always check that the test fails without the fix.

## 8. When to remove the workaround

Once hasskey requires a GHC version in which both #27970 and #28077 are fixed. Repeat §7 with it as well, but do not rely on zero wrong values alone: the rates of the shared case are low and vary.
