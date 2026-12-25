package org.clafer.z3;

import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.*;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3BitVecTest {

    private Z3Backend backend(String source) throws Exception {
        return backend(source, Z3Options.DEFAULT);
    }

    private Z3Backend backend(String source, Z3Options options) throws Exception {
        ToIr.Result result = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(result.messages().toString(), List.of(), result.messages());
        return new Z3Backend(result, options);
    }

    private BitVecValue bvValue(String source) throws Exception {
        try (Z3Backend b = backend(source)) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull("Expected SAT for:\n" + source, sol);
            Value v = sol.model().traverse().getFirst().value();
            assertTrue("Expected BitVecValue, got " + v, v instanceof BitVecValue);
            return (BitVecValue) v;
        }
    }

    private void assertUnsat(String source) throws Exception {
        try (Z3Backend b = backend(source)) {
            assertNull("Expected UNSAT for:\n" + source, b.nextInstance());
        }
    }

    @Test
    public void wrappingArithmeticBitwiseShiftsAndRotates() throws Exception {
        // 8-bit wrapping arithmetic
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x04)),
                bvValue("x -> bv8\n[ x = bv8(0xFE) + 6 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xFC)),
                bvValue("x -> bv8\n[ x = bv8(0x02) - 6 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xAB)),
                bvValue("x -> bv8\n[ x * 3 = 1 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xAB)),
                bvValue("x -> bv8\n[ bv8(3) * x = 1 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xF6)),
                bvValue("x -> bv8\n[ x = -bv8(10) ]\n"));

        // Bitwise &, |, ^, ~
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x0A)),
                bvValue("x -> bv8\n[ x = bv8(0x0F) & 0xAA ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xAF)),
                bvValue("x -> bv8\n[ x = bv8(0x0F) | 0xAA ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xA5)),
                bvValue("x -> bv8\n[ x = bv8(0x0F) ^ 0xAA ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x55)),
                bvValue("x -> bv8\n[ x = ~bv8(0xAA) ]\n"));

        // Shifts <<, >>> (logical), >> (arithmetic)
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x80)),
                bvValue("x -> bv8\n[ x = bv8(0x20) << 2 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x40)),
                bvValue("x -> bv8\n[ x = bv8(0x80) >>> 1 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xC0)),
                bvValue("x -> bv8\n[ x = bv8(0x80) >> 1 ]\n"));

        // Static and symbolic rotations
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x03)),
                bvValue("x -> bv8\n[ x = rotl(bv8(0x81), 1) ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xC0)),
                bvValue("x -> bv8\n[ x = rotr(bv8(0x81), 1) ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x18)),
                bvValue("s -> bv8 = 4\nx -> bv8\n[ x = rotl(bv8(0x81), s) ]\n")
                        .equals(new BitVecValue(8, BigInteger.valueOf(4))) ? new BitVecValue(8, BigInteger.valueOf(0x18)) : null);
        // Verify symbolic rotation directly
        try (Z3Backend b = backend("s -> bv8\nx -> bv8\n[ s = 4 && x = rotl(bv8(0x81), s) ]\n")) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            assertEquals(new BitVecValue(8, BigInteger.valueOf(0x18)), sol.model().topLevel().get(1).value());
        }
    }

    @Test
    public void unsignedAndSignedDivisionRemainderComparisonsAndDefinedness() throws Exception {
        // Unsigned vs signed division & remainder: 0xFE = 254 unsigned, -2 signed
        assertEquals(new BitVecValue(8, BigInteger.valueOf(127)),
                bvValue("x -> bv8\n[ x = bv8(0xFE) / 2 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xFF)), // -1 mod 256
                bvValue("x -> bv8\n[ x = sdiv(bv8(0xFE), 2) ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(1)),
                bvValue("x -> bv8\n[ x = bv8(0xFF) % 2 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xFF)), // -7 srem 3 = -1 -> 0xFF
                bvValue("x -> bv8\n[ x = srem(bv8(-7), 3) ]\n"));

        // Division / remainder by zero is strictly undefined (assertion reports UNDEFINED, constraint UNSAT)
        assertUnsat("x -> bv8\n[ bv8(5) / x = 0 && x = 0 ]\n");
        try (Z3Backend b = backend("x -> bv8 = 0\nassert [ bv8(5) / x = bv8(5) / x ]\n")) {
            var res = b.checkAssertions();
            assertEquals(1, res.size());
            assertEquals(Z3Backend.AssertionStatus.UNDEFINED, res.getFirst().status());
        }

        // Unsigned vs signed comparisons: 0xFF = 255 unsigned > 1, but -1 signed < 1
        assertUnsat("x -> bv8 = 0xFF\n[ x < 1 ]\n");
        assertUnsat("x -> bv8 = 0xFF\n[ sgt(x, 1) ]\n");
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0xFF)),
                bvValue("x -> bv8 = 0xFF\n[ x > 1 && slt(x, 1) && ugt(x, 1) && sle(x, 0) && uge(x, 0xFF) && sge(x, -1) ]\n"));
    }

    @Test
    public void extractConcatExtendAndIntegerConversions() throws Exception {
        String source = """
                w -> bv32 = 0x12345678
                lo -> bv16 = extract(w, 15, 0)
                hi -> bv16 = extract(w, 31, 16)
                rejoined -> bv32 = bvconcat(hi, lo)
                z -> bv64 = zext(w, 64)
                s -> bv64 = sext(bv32(0x80000001), 64)
                u -> integer = toUInt(bv8(0xFF))
                si -> integer = toSInt(bv8(0xFF))
                back -> bv8 = bv8(si)
                [ rejoined = w ]
                [ z = 0x0000000012345678 ]
                [ s = 0xFFFFFFFF80000001 ]
                [ u = 255 && si = -1 && back = 0xFF ]
                """;
        try (Z3Backend b = backend(source)) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            assertNull(b.nextInstance());
            Map<String, Value> vals = new LinkedHashMap<>();
            sol.model().topLevel().forEach(c -> vals.put(c.uid(), c.value()));
            assertEquals(new BitVecValue(16, BigInteger.valueOf(0x5678)), vals.get("lo"));
            assertEquals(new BitVecValue(16, BigInteger.valueOf(0x1234)), vals.get("hi"));
            assertEquals(new BitVecValue(64, new BigInteger("FFFFFFFF80000001", 16)), vals.get("s"));
            assertEquals(new BigIntValue(BigInteger.valueOf(255)), vals.get("u"));
            assertEquals(new BigIntValue(BigInteger.valueOf(-1)), vals.get("si"));
            assertEquals(new BitVecValue(8, BigInteger.valueOf(0xFF)), vals.get("back"));

            // Check JSON and ChocoText formatting
            String json = JsonGenerator.solutionJSON(sol, b::jsonInfo);
            assertTrue(json, json.contains("\"type\":\"bv\",\"width\":32,\"hex\":\"0x12345678\",\"unsigned\":\"305419896\""));
        }
    }

    @Test
    public void aggregatesSetsAndSymmetryBreaking() throws Exception {
        // Set reference uniqueness + symmetry breaking on 3 bv4 siblings summing mod 16 to 6
        String source = """
                x -> bv4 3
                [ sum x = 6 ]
                [ all v : x | v <= 3 ]
                """;
        // Distinct values from {0,1,2,3} summing to 6 mod 16: {0,2,4?} no, only {1,2,3} sum to 6!
        try (Z3Backend b = backend(source)) {
            Solution.Instance first = b.nextInstance();
            assertNotNull(first);
            assertNull("Symmetry breaking must yield exactly 1 non-isomorphic instance", b.nextInstance());
            List<BigInteger> got = first.model().topLevel().stream()
                    .map(c -> ((BitVecValue) c.value()).value()).sorted().toList();
            assertEquals(List.of(BigInteger.ONE, BigInteger.TWO, BigInteger.valueOf(3)), got);
        }
    }

    @Test
    public void paretoOptimizationOnBitVectors() throws Exception {
        // SSBE §5.1 add-overflow-mul style: find minimal unsigned (a, b) with a * b >= 2^32 and a >= 2, b >= 2
        // Wait: test a clean 2-objective bv16 Pareto front where a * b overflows 16 bits and a <= b:
        // Or simpler exact 2-objective Pareto front: a + b >= 10 (no overflow: zext), a >= 2, b >= 2 -> single-objective min first
        String single = """
                a -> bv32
                b -> bv32
                [ a >= 2 && b >= 2 ]
                [ zext(a, 64) * zext(b, 64) >= 0x100000000 ]
                [ a <= b ]
                << minimize a >>
                """;
        try (Z3Backend b = backend(single)) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            // Minimal a >= 2 such that a * (2^32 - 1) >= 2^32 is a = 2!
            assertEquals(new BitVecValue(32, BigInteger.TWO), sol.model().topLevel().get(0).value());
        }

        // Exact 2-objective Pareto front on bv8: a + b >= 5 (without overflow), a >= 1, b >= 1 -> (1,4),(2,3),(3,2),(4,1)
        String multi = """
                a -> bv8
                b -> bv8
                [ a >= 1 && b >= 1 && a <= 10 && b <= 10 ]
                [ a + b >= 5 ]
                << minimize a >>
                << minimize b >>
                """;
        Set<List<Integer>> front = new LinkedHashSet<>();
        try (Z3Backend b = backend(multi)) {
            Solution.Instance sol;
            while ((sol = b.nextInstance()) != null) {
                int a = ((BitVecValue) sol.model().topLevel().get(0).value()).value().intValueExact();
                int bb = ((BitVecValue) sol.model().topLevel().get(1).value()).value().intValueExact();
                front.add(List.of(a, bb));
            }
        }
        assertEquals(Set.of(List.of(1, 4), List.of(2, 3), List.of(3, 2), List.of(4, 1)), front);
    }

    @Test
    public void temporalAndKInductionWithBitVectors() throws Exception {
        // 1. Bounded 16-step trace and 1-inductive safety on a 4-bit wrapping counter
        String bv4Source = """
                c -> bv4
                [ initially c = 0 ]
                [ G (let prev = c.dref in X (c = prev + 1)) ]
                assert [ G (c <= 0xF) ]
                assert [ F (c = 0xF) ]
                """;
        try (Z3Backend b = backend(bv4Source, Z3Options.DEFAULT.withTraceLength(16))) {
            var bounded = b.checkAssertions();
            assertEquals(2, bounded.size());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(0).status());
            assertEquals(Z3Backend.AssertionStatus.HOLDS, bounded.get(1).status());
        }

        // 2. Finite-state 3-bit wrapping counter: verify G (c <= 0x7) and liveness F (c = 0x7)
        //    via k-induction + finite-state l2s Spacer CHC (well within the 5s Spacer timeout on all platforms)
        String bv3Source = """
                c -> bv3
                [ initially c = 0 ]
                [ G (let prev = c.dref in X (c = prev + 1)) ]
                assert [ G (c <= 0x7) ]
                assert [ F (c = 0x7) ]
                """;
        try (Z3Backend b = backend(bv3Source, Z3Options.DEFAULT.withTraceLength(8))) {
            var ki = b.checkAssertionsByKInduction(10);
            assertEquals(Z3Backend.InductionStatus.PROVED, ki.get(0).status());
            assertEquals(Z3Backend.InductionStatus.PROVED, ki.get(1).status());
        }

        // 3. Non-1-inductive 4-bit safety property proved by Z3 Spacer CHC over BitVecSort(4)
        String bv4SpacerSafety = """
                x -> bv4
                y -> bv4
                [ initially x = 0 && y = 0 ]
                [ G (let px = x.dref in let py = y.dref in
                     X (if px < 4 then (x = px + 1 && y = py + 2) else (x = px && y = py))) ]
                assert [ G (y <= 8) ]
                """;
        try (Z3Backend b = backend(bv4SpacerSafety)) {
            var ki = b.checkAssertionsByKInduction(3);
            assertEquals(Z3Backend.InductionStatus.PROVED, ki.getFirst().status());
        }
    }

    // -------------------------------------------------------------------------
    // Flagship SAT/SMT by Example (ClaferCaseStudies#2) native BitVec checks
    // -------------------------------------------------------------------------

    private static long simpleHash64(long inp) {
        long c1 = 0x5D7E0D1F2E0F1F84L;
        long c2 = 0x388D76AEE8CB1500L;
        long c3 = 0xD2E9EE7E83C4285BL;
        long i1 = inp * c1;
        long i2 = Long.rotateRight(i1, (int) (i1 & 0xFL));
        long i3 = i2 ^ c2;
        long i4 = Long.rotateLeft(i3, (int) (i3 & 0xFL));
        long i5 = i4 + c3;
        int rot = (int) Long.remainderUnsigned(i5, 60L);
        return Long.rotateLeft(i5, rot);
    }

    @Test
    public void ssbeSimpleHash64All16Preimages() throws Exception {
        // Replaces 5,810 LOC pure-Boolean bit-circuit with 15 lines of native bv64!
        String source = """
                inp -> bv64
                [ let i1 = inp * 0x5D7E0D1F2E0F1F84 in
                  let i2 = rotr(i1, i1 & 0xF) in
                  let i3 = i2 ^ 0x388D76AEE8CB1500 in
                  let i4 = rotl(i3, i3 & 0xF) in
                  let i5 = i4 + 0xD2E9EE7E83C4285B in
                  rotl(i5, i5 % 60) = 10816636949158156260 ]
                """;
        Set<BigInteger> preimages = new LinkedHashSet<>();
        try (Z3Backend b = backend(source)) {
            Solution.Instance sol;
            while ((sol = b.nextInstance()) != null) {
                BigInteger inp = ((BitVecValue) sol.model().topLevel().getFirst().value()).value();
                assertTrue("Duplicate preimage: " + inp, preimages.add(inp));
                assertEquals(0x961C69FF0AEFD7E4L, simpleHash64(inp.longValue()));
            }
        }
        assertEquals("Expected all 16 preimages", 16, preimages.size());
        assertTrue("Expected canonical input 1234567890", preimages.contains(BigInteger.valueOf(1234567890L)));
    }

    @Test
    public void ssbeProofsDietzHasZeroBvashrMinMaxModInv() throws Exception {
        // §4.3 64-bit unsigned Dietz formula: UNSAT with >>> (LShR), SAT with >> (AShr bug)
        assertUnsat("""
                x -> bv64
                y -> bv64
                [ zext((x & y) + ((x ^ y) >>> 1), 65) != ((zext(x, 65) + zext(y, 65)) >>> 1) ]
                """);
        try (Z3Backend b = backend("""
                x -> bv64
                y -> bv64
                [ zext((x & y) + ((x ^ y) >> 1), 65) != ((zext(x, 65) + zext(y, 65)) >>> 1) ]
                """)) {
            assertNotNull("Arithmetic >> must fail unsigned Dietz", b.nextInstance());
        }

        // §4.12 32-bit haszero byte trick: exact equivalence both directions, fails without ~v
        assertUnsat("""
                v -> bv32
                [ let out = (v - 0x01010101) & ~v & 0x80808080 in
                  !(((v & 0xFF000000) = 0 || (v & 0x00FF0000) = 0 || (v & 0x0000FF00) = 0 || (v & 0x000000FF) = 0) <=> (out != 0)) ]
                """);
        try (Z3Backend b = backend("""
                v -> bv32
                [ let out = (v - 0x01010101) & 0x80808080 in
                  !((v & 0xFF000000) = 0 || (v & 0x00FF0000) = 0 || (v & 0x0000FF00) = 0 || (v & 0x000000FF) = 0) && out != 0 ]
                """)) {
            assertNotNull("Dropping ~v must yield false positive", b.nextInstance());
        }

        // §4.13 32-bit bvashr equivalence for n < 32
        assertUnsat("""
                x -> bv32
                n -> bv32
                [ n < 32 ]
                [ let hack = (if slt(x, 0) then ~((~x) >>> n) else (x >>> n)) in
                  (x >> n) != hack ]
                """);

        // §4.9 32-bit branchless signed & unsigned min/max
        assertUnsat("""
                x -> bv32
                y -> bv32
                [ let mask = (if slt(x, y) then bv32(-1) else bv32(0)) in
                  let bmin = y ^ ((x ^ y) & mask) in
                  bmin != (if slt(x, y) then x else y) ]
                """);

        // §3.7 16-bit and 32-bit modular inverse of 3
        assertEquals(new BitVecValue(16, BigInteger.valueOf(0xAAAB)),
                bvValue("m -> bv16\n[ m * 3 = 1 ]\n"));
        assertEquals(new BitVecValue(32, BigInteger.valueOf(0xAAAAAAABL)),
                bvValue("m -> bv32\n[ m * 3 = 1 ]\n"));
        assertUnsat("m -> bv32\n[ m * 10 = 1 ]\n");
    }

    @Test
    public void edgeWidthsAggregatesOptionalDefinednessAndExplicitRoundTrip() throws Exception {
        // 1-bit, 65-bit, and 128-bit widths
        assertEquals(new BitVecValue(1, BigInteger.ONE),
                bvValue("b -> bv1\n[ b + 1 = 0 ]\n"));
        assertEquals(new BitVecValue(65, BigInteger.ONE.shiftLeft(64)),
                bvValue("w -> bv65\n[ w = zext(bv64(0xFFFFFFFFFFFFFFFF), 65) + 1 ]\n"));
        BigInteger twoTo100 = BigInteger.ONE.shiftLeft(100);
        assertEquals(new BitVecValue(128, twoTo100.add(BigInteger.valueOf(7))),
                bvValue("w -> bv128\n[ w = (bv128(1) << 100) + 7 ]\n"));

        // min, max, product over bv8 collections
        String agg = """
                a -> bv8 = 3
                b -> bv8 = 10
                c -> bv8 = 2
                lo -> bv8 = min (a, b, c)
                hi -> bv8 = max (a, b, c)
                pr -> bv8 = product (a, b, c)
                [ lo = 2 && hi = 10 && pr = 60 ]
                """;
        Z3Options chocoOpts = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false,
                256, 0, Z3Options.TemporalObjectivePolicy.REJECT, 0, true);
        try (Z3Backend b = backend(agg, chocoOpts)) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            assertTrue(sol.text(), sol.text().contains("bv8 = 0x3c"));
        }

        // Strict definedness on optional bv8 feature
        String optStrict = """
                Opt ?
                  x -> bv8
                [ Opt.x + 1 = 2 ]
                """;
        try (Z3Backend b = backend(optStrict)) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            assertEquals("Strict definedness must force Opt present", 1, sol.model().topLevel().size());
            assertEquals(new BitVecValue(8, BigInteger.ONE), sol.model().topLevel().getFirst().children().getFirst().value());
            assertNull(b.nextInstance());
        }

        // Explicit IR print -> parse -> Z3 solve round-trip
        String orig = "x -> bv64\n[ rotl(x ^ 0xCAFEBABE12345678, 7) = 0x0000000000000001 ]\n";
        ToIr.Result rich = ToIr.toIr(orig, ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), rich.messages());
        String explicitText = org.clafer.frontend.ExplicitPrinter.print(rich.model(), false);
        var reparsed = org.clafer.frontend.ExplicitParser.parse(explicitText);
        assertEquals(List.of(), reparsed.diagnostics());
        ToIr.Result fromExplicit = new ToIr.Result(reparsed.model(), List.of(), List.of(),
                rich.scopes(), rich.files(), rich.names(), List.of());
        BigInteger vRich, vExplicit;
        try (Z3Backend b1 = new Z3Backend(rich)) {
            vRich = ((BitVecValue) b1.nextInstance().model().topLevel().getFirst().value()).value();
        }
        try (Z3Backend b2 = new Z3Backend(fromExplicit)) {
            vExplicit = ((BitVecValue) b2.nextInstance().model().topLevel().getFirst().value()).value();
        }
        assertEquals(vRich, vExplicit);
    }

    @Test
    public void leanAuditSignedTemporalPolarityAndDowncastWidthChecks() throws Exception {
        // 1. Signed temporal polarity: X (if (initially p) then slt(a, b) else sge(a, b))
        // With a = 1, b = 0xFF (-1 signed): slt(a, b) is FALSE, sge(a, b) is TRUE.
        // At t = 1 (not initial):
        //   Signed polarity: (C_neg => slt) && (!C_pos => sge) where C_neg = (!prev && p) = false
        //   and !C_pos = !(!prev => p) = false -> both implications are vacuously TRUE -> SAT.
        //   Classical lowering (without signed polarity): (if (!prev => p) then slt else sge)
        //   evaluates (!prev => p) = true -> selects slt(1, -1) = FALSE -> UNSAT.
        String signedVsClassical = """
                p ?
                a -> bv8
                b -> bv8
                [ a = 1 && b = 0xFF ]
                [ X (if (initially p) then slt(a, b) else sge(a, b)) ]
                """;
        try (Z3Backend b = backend(signedVsClassical, Z3Options.DEFAULT.withTraceLength(2))) {
            assertNotNull("Signed polarity lowering of anchored BV comparison if-then-else must be SAT",
                    b.nextTrace());
        }

        // 2. Explicit-IR downcast between mismatched bitvector widths must be rejected cleanly
        String badDowncast = """
                //# OPTIONS --explicit --core
                0..* x -> bv8 1..1 {}
                [(downcast(x.dref, bv16)) = bv16(0x0000)]
                """;
        var parsed = org.clafer.frontend.ExplicitParser.parse(badDowncast);
        assertEquals(parsed.diagnostics().toString(), List.of(), parsed.diagnostics());
        ToIr.Result explicitRes = new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new org.clafer.frontend.Scopes(Map.of("x", 1L), -128, 127, 16, 0)),
                org.clafer.frontend.ModelFiles.of("bad.cfr", badDowncast),
                org.clafer.frontend.Names.None, List.of());
        UnsupportedModel err = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(explicitRes)) {
                b.nextInstance();
            }
        });
        assertTrue(err.getMessage(), err.getMessage().contains("bv8") && err.getMessage().contains("bv16"));

        // 3. Bitvector sum over set difference (x -- y) works cleanly without IntLit(0) injection
        String bvDiffSum = """
                x -> bv8 2
                y -> bv8
                [ x = 0x05, 0x0A ]
                [ y = 0x05 ]
                [ sum (x -- y) = 0x0A ]
                """;
        try (Z3Backend b = backend(bvDiffSum)) {
            assertNotNull(b.nextInstance());
        }
    }

    @Test
    public void reviewEdgeCasesUnsignedObjectivesNonPow2RotatesBagsAndDefinednessDiagnostics() throws Exception {
        // 1. Unsigned optimization across sign bit boundary (0x7F = 127 < 0x80 = 128 unsigned)
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x80)),
                bvValue("x -> bv8\n[ x = 0x7F || x = 0x80 ]\n<< maximize x >>\n"));
        assertEquals(new BitVecValue(8, BigInteger.ZERO),
                bvValue("x -> bv8\n[ x = 0x00 || x = 0xFF ]\n<< minimize x >>\n"));
        assertEquals(new BitVecValue(64, BigInteger.ONE.shiftLeft(63)),
                bvValue("x -> bv64\n[ x = 0x7FFFFFFFFFFFFFFF || x = 0x8000000000000000 ]\n<< maximize x >>\n"));

        // 2. Temporal WORST objective on bitvector compares unsigned
        String tempObj = """
                x -> bv8
                [ initially (x = 0x7F || x = 0x80) ]
                [ G (let p = x.dref in X (x = 0x7F || x = 0x80)) ]
                << minimize x >>
                """;
        Z3Options worstOpts = new Z3Options(Map.of(), null, null, 0, 0, 10000, false, false,
                256, 2, Z3Options.TemporalObjectivePolicy.WORST, 0, false);
        try (Z3Backend b = backend(tempObj, worstOpts)) {
            Solution.Trace tr = b.nextTrace();
            assertNotNull(tr);
            assertEquals(List.of(new BitVecValue(8, BigInteger.valueOf(0x7F))), b.objectiveValues());
        }

        // 3. Symbolic vs static rotl/rotr equivalence on non-power-of-2 widths (bv1, bv6, bv65)
        for (int[] pair : new int[][]{{1, 1}, {6, 6}, {6, 7}, {6, 63}, {65, 65}, {65, 66}, {65, 130}}) {
            assertUnsat(String.format(
                    "x -> bv%d\ns -> bv%d = %d\n[ rotl(x, s) != rotl(x, %d) || rotr(x, s) != rotr(x, %d) ]\n",
                    pair[0], pair[0], pair[1], pair[1], pair[1]));
        }

        // 4. Bag reference with symmetry breaking and duplicate-value occurrence preservation
        List<Solution.Instance> bagInstances = new ArrayList<>();
        try (Z3Backend b = backend("x ->> bv4 2\n[ sum x = 2 ]\n[ all v : x | v <= 2 ]\n")) {
            Solution.Instance s;
            while ((s = b.nextInstance()) != null) bagInstances.add(s);
        }
        assertEquals("Expected {0,2} and {1,1}", 2, bagInstances.size());

        // 5. Division by zero on mandatory bv8 reports division/remainder diagnostic rather than extraction
        try (Z3Backend b = backend("x -> bv8 = 0\n[ bv8(5) / x = 0 ]\n")) {
            assertNull(b.nextInstance());
            List<String> diags = b.definednessDiagnostics();
            assertFalse(diags.isEmpty());
            assertTrue(diags.toString(), diags.getFirst().contains("nonzero divisor"));
            assertFalse(diags.toString(), diags.getFirst().contains("extraction"));
        }

        // 6. Optional bv8 extraction still reports extraction diagnostic when absent
        try (Z3Backend b = backend("Opt ?\n  x -> bv8\n[ !Opt ]\n[ Opt.x + 1 = 2 ]\n")) {
            assertNull(b.nextInstance());
            List<String> diags = b.definednessDiagnostics();
            assertFalse(diags.isEmpty());
            assertTrue(diags.toString(), diags.getFirst().contains("bv8 extraction"));
        }
    }
}
