{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

-- Run with make test-bpf-rewrite. These four arithmetic fragments come from
-- Linux tools/testing/selftests/bpf/progs at 7a632bb2cc8f. The inputs already
-- have unsigned literal widths, explicit widening and inlined pure helpers.
-- All shift counts are in range and all divisors are nonzero in these fixtures.
module Main where

import Control.Monad (unless, when)
import Language.Haskell.TH (recover)
import Language.Haskell.TH.Quote (quoteExp)
import System.Exit (die)

import BpfRewriteLexer (scanTokens)
import BpfRewriteParser (Rule(Rewrite), Src, Rust, parseBpfRewrite)
import BpfRewritePP (ppRule, ppRust)
import qualified BpfRewriteQQ as B

both :: Src -> Src -> (Rust -> Rust -> Rust) -> Rust
both a b f = f (lower a) (lower b)

lower :: Src -> Rust
lower [B.src| $Atom:a |] = [B.rust| $Atom:a |]
lower [B.src| u64($Src:a) |] =
    let x = lower a in [B.rust| ($Rust:x as u64) |]
lower [B.src| ($Src:a + $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.wrapping_add($Rust:y) |]
lower [B.src| ($Src:a - $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.wrapping_sub($Rust:y) |]
lower [B.src| ($Src:a * $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.wrapping_mul($Rust:y) |]
lower [B.src| ($Src:a << $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.wrapping_shl($Rust:y) |]
lower [B.src| ($Src:a >> $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.wrapping_shr($Rust:y) |]
lower [B.src| ($Src:a / $Src:b) |] =
    both a b $ \x y -> [B.rust| ($Rust:x / $Rust:y) |]
lower [B.src| ($Src:a ?: $Src:b) |] =
    both a b $ \x y -> [B.rust| (match $Rust:x { 0 => $Rust:y, nonzero => nonzero }) |]
lower [B.src| min($Src:a, $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.min($Rust:y) |]
lower [B.src| max($Src:a, $Src:b) |] =
    both a b $ \x y -> [B.rust| $Rust:x.max($Rust:y) |]
lower other = error ("Unexpected source expression " ++ show other)

check :: String -> Rule -> IO ()
check name rule@(Rewrite pos src expected) = do
    let actual = lower src
        printed = ppRule (Rewrite pos src actual)
    unless (actual == expected) $
        die $ name ++ " expected " ++ ppRust expected ++ "\nGot " ++ ppRust actual
    case scanTokens printed >>= parseBpfRewrite of
        Right reparsed | reparsed == rule -> putStrLn $ "OK " ++ name
        result -> die $ name ++ " failed to round-trip\n" ++ printed ++ "\n" ++ show result
check name other = die $ name ++ " expected a rewrite, got " ++ show other

main :: IO ()
main = do
    -- bpf_cubic.c. With snd_cwnd = 2 the quotient is 1. Without parentheses
    -- .max(2) binds to 1024 and leaves the window at 1 instead of 2.
    check "CUBIC" [B.rule|
        max(((snd_cwnd * 717u32) / 1024u32), 2u32)
        => (snd_cwnd.wrapping_mul(717u32) / 1024u32).max(2u32)
        |]
    -- Ask the generated quoter about the broken rule during compilation.
    -- Discard its result so unbound splice names cannot cause a false pass.
    when $(recover [| False |] (quoteExp B.rust "$Rust:x / $Rust:y" >> [| True |])) $
        die "Rust quoter accepted an unparenthesized division"

    -- bpf_dctcp.c
    check "DCTCP" [B.rule|
        max((snd_cwnd - ((snd_cwnd * dctcp_alpha) >> 11u32)), 2u32)
        => snd_cwnd.wrapping_sub(snd_cwnd.wrapping_mul(dctcp_alpha).wrapping_shr(11u32)).max(2u32)
        |]

    -- tcp_ca_write_sk_pacing.c. Widen only after the first multiplication.
    check "pacing" [B.rule|
        min((((u64((snd_cwnd * mss_cache)) * 1000000u64) << 3u32)
             / u64((srtt_us ?: (1u32 << 3u32)))), sk_max_pacing_rate)
        => ((snd_cwnd.wrapping_mul(mss_cache) as u64).wrapping_mul(1000000u64).wrapping_shl(3u32)
            / ((match srtt_us { 0 => 1u32.wrapping_shl(3u32), nonzero => nonzero }) as u64))
           .min(sk_max_pacing_rate)
        |]
    check "app_limited" [B.rule|
        ((delivered + ((packets_out - (sacked_out + lost_out)) + retrans_out)) ?: 1u32)
        => (match delivered.wrapping_add(packets_out.wrapping_sub(sacked_out.wrapping_add(lost_out))
                                                    .wrapping_add(retrans_out))
            { 0 => 1u32, nonzero => nonzero })
        |]
