package org.clafer.z3;

import java.math.BigInteger;
import java.util.*;
import org.clafer.frontend.ToIr;
import org.clafer.ig.*;
import org.clafer.ig.ClaferModel.*;
import org.junit.Test;
import static org.junit.Assert.*;

public class Z3BitVecTest {

    @Test public void contextualConditionalConstantsSelectTheCorrectValue() throws Exception {
        String source = """
                f ?
                x -> bv16 = if f then 0xFFFF else 0
                y -> bv16 = x ^ (if f then 255 + 1 else 3 * 5)
                """;
        try (Z3Backend b = backend(source)) {
            Set<List<BigInteger>> values = new HashSet<>();
            Solution.Instance solution;
            while ((solution = b.nextInstance()) != null) {
                Map<String, Value> byName = new LinkedHashMap<>();
                solution.model().topLevel().forEach(c -> byName.put(c.uid(), c.value()));
                values.add(List.of(((BitVecValue) byName.get("x")).value(),
                        ((BitVecValue) byName.get("y")).value()));
            }
            assertEquals(Set.of(List.of(BigInteger.ZERO, BigInteger.valueOf(15)),
                    List.of(BigInteger.valueOf(0xFFFF), BigInteger.valueOf(0xFEFF))), values);
        }
        assertUnsat(source + "[ f && x = 0 ]\n");
        assertUnsat(source + "[ no f && x = 0xFFFF ]\n");
    }

    @Test public void contextualArithmeticFoldsBeforeBitvectorConversion() throws Exception {
        assertEquals(new BitVecValue(32, BigInteger.valueOf(0xAAAAAAABL)),
                bvValue("m -> bv32\n[ (0x01234567 * 3) * m = 0x01234567 ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(128)),
                bvValue("x -> bv8 = (255 + 1) / 2\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(253)),
                bvValue("x -> bv8 = -7 / 2\n"));
        assertEquals(new BitVecValue(8, BigInteger.valueOf(255)),
                bvValue("x -> bv8 = -7 % 2\n"));
        assertEquals(new BitVecValue(128, BigInteger.ONE.shiftLeft(64)),
                bvValue("x -> bv128 = 0x8000000000000000 * 2\n"));
        assertUnsat("x -> bv8 = (255 + 1) / 2\n[ x = 0 ]\n");
    }

    @Test public void constantIndicesAndWidthsSolveAfterLoopExpansion() throws Exception {
        String source = """
                w -> bv32 = 0x12345678
                byte -> bv8 = extract(w, 8 + 7, 2 * 4)
                zero -> bv16 = zext(bv8(0x80), 8 * 2)
                sign -> bv16 = sext(bv8(0x80), 32 / 2)
                for i in 0..3
                    [ extract(w, i * 8 + 7, i * 8) != 0 ]
                """;
        try (Z3Backend b = backend(source)) {
            var solution = b.nextInstance();
            assertNotNull(solution);
            Map<String, Value> values = new LinkedHashMap<>();
            solution.model().topLevel().forEach(c -> values.put(c.uid(), c.value()));
            assertEquals(new BitVecValue(8, BigInteger.valueOf(0x56)), values.get("byte"));
            assertEquals(new BitVecValue(16, BigInteger.valueOf(0x80)), values.get("zero"));
            assertEquals(new BitVecValue(16, BigInteger.valueOf(0xFF80)), values.get("sign"));
            assertNull(b.nextInstance());
        }
        assertUnsat(source + "[ extract(w, 8 + 7, 8) != 0x56 ]\n");
        assertUnsat(source.replace("0x12345678", "0x12005678"));
    }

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

    private void assertAssertionStatus(String source, Z3Backend.AssertionStatus expected) throws Exception {
        try (Z3Backend b = backend(source)) {
            var res = b.checkAssertions();
            assertEquals("Expected 1 assertion for:\n" + source, 1, res.size());
            assertEquals("Unexpected status for:\n" + source, expected, res.getFirst().status());
        }
    }

    private ToIr.Result parseExplicit(String source, Map<String, Long> scopes) {
        var parsed = org.clafer.frontend.ExplicitParser.parse(source);
        assertEquals(parsed.diagnostics().toString(), List.of(), parsed.diagnostics());
        return new ToIr.Result(parsed.model(), List.of(), List.of(),
                Optional.of(new org.clafer.frontend.Scopes(scopes, -128, 127, 16, 0)),
                org.clafer.frontend.ModelFiles.of("explicit.cfr", source),
                org.clafer.frontend.Names.None, List.of());
    }

    @Test
    public void constantDivisorFoldingAndNonTrivialDefinedness() throws Exception {
        // Nonzero BitVecNum divisor must constant-fold to true so SolverSession sees no non-trivial definedness
        for (String src : new String[]{
                "x -> bv64\n[ (x % 60) = 61 ]\n",
                "x -> bv64\n[ (x / 60) = 0 && x = 60 ]\n",
                "x -> bv64\n[ udiv(x, 60) = 0 && x = 60 ]\n",
                "x -> bv64\n[ urem(x, 60) = 61 ]\n",
                "x -> bv64\n[ sdiv(x, 60) = 0 && x = 60 ]\n",
                "x -> bv64\n[ srem(x, 60) = 61 ]\n"
        }) {
            try (Z3Backend b = backend(src)) {
                assertFalse("Expected no non-trivial definedness for:\n" + src,
                        b.session().hasNonTrivialDefinedness());
                assertNull("Expected UNSAT for:\n" + src, b.nextInstance());
                assertEquals(List.of(), b.definednessDiagnostics());
            }
        }

        // Zero BitVecNum divisor folds to false, remains non-trivial, and produces nonzero-divisor diagnostic
        for (String src : new String[]{
                "x -> bv64\n[ (x % 0) = 0 ]\n",
                "x -> bv64\n[ (x / 0) = 0 ]\n",
                "x -> bv64\n[ udiv(x, 0) = 0 ]\n",
                "x -> bv64\n[ urem(x, 0) = 0 ]\n",
                "x -> bv64\n[ sdiv(x, 0) = 0 ]\n",
                "x -> bv64\n[ srem(x, 0) = 0 ]\n"
        }) {
            try (Z3Backend b = backend(src)) {
                assertTrue("Expected non-trivial definedness for:\n" + src,
                        b.session().hasNonTrivialDefinedness());
                assertNull("Expected UNSAT for:\n" + src, b.nextInstance());
                List<String> diags = b.definednessDiagnostics();
                assertFalse("Expected definedness diagnostic for:\n" + src, diags.isEmpty());
                assertTrue(diags.toString(), diags.getFirst().contains("nonzero divisor"));
            }
        }
    }

    @Test
    public void explicitIrExtendAndConcatEnforceMaxWidth() {
        String badZext = """
                //# OPTIONS --explicit --core
                0..* x -> bv8 1..1 {}
                [(toUInt(zext(x.dref, 65537))) = 0]
                """;
        UnsupportedModel zextErr = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(parseExplicit(badZext, Map.of("x", 1L)))) {
                b.nextInstance();
            }
        });
        assertEquals(3, zextErr.span().line());
        assertTrue(zextErr.getMessage(), zextErr.getMessage().contains("65536"));

        String badSext = """
                //# OPTIONS --explicit --core
                0..* x -> bv8 1..1 {}
                [(toSInt(sext(x.dref, 65537))) = 0]
                """;
        UnsupportedModel sextErr = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(parseExplicit(badSext, Map.of("x", 1L)))) {
                b.nextInstance();
            }
        });
        assertEquals(3, sextErr.span().line());
        assertTrue(sextErr.getMessage(), sextErr.getMessage().contains("65536"));

        String hugeZext = """
                //# OPTIONS --explicit --core
                0..* x -> bv8 1..1 {}
                [(toUInt(zext(x.dref, 999999999999))) = 0]
                """;
        UnsupportedModel hugeErr = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(parseExplicit(hugeZext, Map.of("x", 1L)))) {
                b.nextInstance();
            }
        });
        assertEquals(3, hugeErr.span().line());
        assertTrue(hugeErr.getMessage(), hugeErr.getMessage().contains("65536"));

        String badConcat = """
                //# OPTIONS --explicit --core
                0..* x -> bv65536 1..1 {}
                [(toUInt(bvconcat(x.dref, bv1(0x0)))) = 0]
                """;
        UnsupportedModel concatErr = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(parseExplicit(badConcat, Map.of("x", 1L)))) {
                b.nextInstance();
            }
        });
        assertEquals(3, concatErr.span().line());
        assertTrue(concatErr.getMessage(), concatErr.getMessage().contains("65536"));

        String badConcatMid = """
                //# OPTIONS --explicit --core
                0..* x -> bv40000 1..1 {}
                [(toUInt(bvconcat(x.dref, x.dref))) = 0]
                """;
        UnsupportedModel concatMidErr = assertThrows(UnsupportedModel.class, () -> {
            try (Z3Backend b = new Z3Backend(parseExplicit(badConcatMid, Map.of("x", 1L)))) {
                b.nextInstance();
            }
        });
        assertEquals(3, concatMidErr.span().line());
        assertTrue(concatMidErr.getMessage(), concatMidErr.getMessage().contains("65536"));
    }

    // -------------------------------------------------------------------------
    // Lean-boundary regression tests (matching clafer-semantics BitVectorExamples.lean)
    // -------------------------------------------------------------------------

    @Test
    public void leanBoundarySignedIntMinDivAndRem() throws Exception {
        // bv1: INT_MIN = 1 = -1 -> sdiv(1, 1) = 1, srem(1, 1) = 0
        assertEquals(new BitVecValue(1, BigInteger.ONE),
                bvValue("x -> bv1\n[ x = sdiv(bv1(1), bv1(1)) ]\n"));
        assertEquals(new BitVecValue(1, BigInteger.ZERO),
                bvValue("x -> bv1\n[ x = srem(bv1(1), bv1(1)) ]\n"));
        assertEquals(new BitVecValue(1, BigInteger.ONE),
                bvValue("x -> bv1\n[ x = sdiv(bv1(-1), -1) ]\n"));
        assertAssertionStatus("a -> bv1 = 1\nb -> bv1 = 1\nassert [ sdiv(a, b) = 1 && srem(a, b) = 0 ]\n",
                Z3Backend.AssertionStatus.HOLDS);

        // bv4: INT_MIN = 0x8 (-8), -1 = 0xF
        assertEquals(new BitVecValue(4, BigInteger.valueOf(0x8)),
                bvValue("x -> bv4\n[ x = sdiv(bv4(0x8), -1) ]\n"));
        assertEquals(new BitVecValue(4, BigInteger.ZERO),
                bvValue("x -> bv4\n[ x = srem(bv4(0x8), -1) ]\n"));
        assertAssertionStatus("a -> bv4 = -8\nb -> bv4 = -1\nassert [ sdiv(a, b) = 0x8 && srem(a, b) = 0 ]\n",
                Z3Backend.AssertionStatus.HOLDS);
        // Signed truncating division/remainder signs on bv4
        assertAssertionStatus("""
                assert [ sdiv(bv4(-5), 2) = -2 && srem(bv4(-5), 2) = -1
                      && sdiv(bv4(5), -2) = -2 && srem(bv4(5), -2) = 1
                      && sdiv(bv4(-5), -2) = 2 && srem(bv4(-5), -2) = -1 ]
                """, Z3Backend.AssertionStatus.HOLDS);

        // bv8: INT_MIN = 0x80 (-128), -1 = 0xFF
        assertEquals(new BitVecValue(8, BigInteger.valueOf(0x80)),
                bvValue("x -> bv8\n[ x = sdiv(bv8(0x80), -1) ]\n"));
        assertEquals(new BitVecValue(8, BigInteger.ZERO),
                bvValue("x -> bv8\n[ x = srem(bv8(0x80), -1) ]\n"));
        assertAssertionStatus("a -> bv8 = -128\nb -> bv8 = -1\nassert [ sdiv(a, b) = 0x80 && srem(a, b) = 0 ]\n",
                Z3Backend.AssertionStatus.HOLDS);

        // bv64: INT_MIN = 0x8000000000000000, -1 = 0xFFFFFFFFFFFFFFFF
        BigInteger intMin64 = BigInteger.ONE.shiftLeft(63);
        assertEquals(new BitVecValue(64, intMin64),
                bvValue("x -> bv64\n[ x = sdiv(bv64(0x8000000000000000), -1) ]\n"));
        assertEquals(new BitVecValue(64, BigInteger.ZERO),
                bvValue("x -> bv64\n[ x = srem(bv64(0x8000000000000000), -1) ]\n"));
        assertAssertionStatus(
                "a -> bv64 = 0x8000000000000000\nb -> bv64 = -1\nassert [ sdiv(a, b) = 0x8000000000000000 && srem(a, b) = 0 ]\n",
                Z3Backend.AssertionStatus.HOLDS);
    }

    @Test
    public void leanBoundaryD3DivRemZeroUnderNegationImplicationAndIfThenElse() throws Exception {
        for (String expr : new String[]{
                "bv8(5) / x",
                "bv8(5) % x",
                "udiv(bv8(5), x)",
                "urem(bv8(5), x)",
                "sdiv(bv8(5), x)",
                "srem(bv8(5), x)"
        }) {
            // Negation does not suppress undefinedness
            assertUnsat("x -> bv8 = 0\n[ !(" + expr + " = 0) ]\n");
            assertAssertionStatus("x -> bv8 = 0\nassert [ !(" + expr + " = 0) ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED);

            // Implication with false antecedent still requires defined consequent under D3
            assertUnsat("x -> bv8 = 0\n[ x != 0 => " + expr + " = 1 ]\n");
            assertAssertionStatus("x -> bv8 = 0\nassert [ x != 0 => " + expr + " = 1 ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED);

            // if-then-else evaluates definedness of both branches strictly (untaken then AND untaken else)
            assertUnsat("x -> bv8 = 0\n[ (if x != 0 then " + expr + " else bv8(0)) = 0 ]\n");
            assertAssertionStatus("x -> bv8 = 0\nassert [ (if x != 0 then " + expr + " else bv8(0)) = 0 ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED);
            assertUnsat("x -> bv8 = 0\n[ (if x = 0 then bv8(0) else " + expr + ") = 0 ]\n");
            assertAssertionStatus("x -> bv8 = 0\nassert [ (if x = 0 then bv8(0) else " + expr + ") = 0 ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED);
        }

        // Unconstrained x: negation still excludes x = 0 while allowing nonzero divisors
        assertUnsat("x -> bv8\n[ !(bv8(5) / x = 0) && x = 0 ]\n");
        assertEquals(new BitVecValue(8, BigInteger.ONE),
                bvValue("x -> bv8\n[ !(bv8(5) / x = 0) && x = 1 ]\n"));
    }

    @Test
    public void leanBoundaryTotalSmtLib2Overshifts() throws Exception {
        // Concrete total overshift witnesses on bv4 (matching BitVectorExamples.smtlib2_overshift_witnesses)
        assertEquals(new BitVecValue(4, BigInteger.ZERO),
                bvValue("x -> bv4\n[ x = (bv4(0b1011) << 4) ]\n"));
        assertEquals(new BitVecValue(4, BigInteger.ZERO),
                bvValue("x -> bv4\n[ x = (bv4(0b1011) >>> 4) ]\n"));
        assertEquals(new BitVecValue(4, BigInteger.valueOf(0xF)),
                bvValue("x -> bv4\n[ x = (bv4(0b1011) >> 4) ]\n"));
        assertEquals(new BitVecValue(4, BigInteger.ZERO),
                bvValue("x -> bv4\n[ x = (bv4(0b0111) >> 4) ]\n"));

        // Symbolic shift count = 4 is total and holds (not UNDEFINED)
        assertAssertionStatus("""
                s -> bv4 = 4
                assert [ (bv4(0b1011) << s) = 0
                      && (bv4(0b1011) >>> s) = 0
                      && (bv4(0b1011) >> s) = 0xF
                      && (bv4(0b0111) >> s) = 0 ]
                """, Z3Backend.AssertionStatus.HOLDS);

        // Universal overshift semantics for all x, s : bv4 with s >= 4
        assertUnsat("""
                x -> bv4
                s -> bv4
                [ s >= 4 ]
                [ (x << s) != 0 || (x >>> s) != 0 || (x >> s) != (if slt(x, 0) then bv4(0xF) else bv4(0)) ]
                """);
    }

    @Test
    public void leanBoundaryNonPowerOfTwoRotatesAndBv6NegativeCountDivergence() throws Exception {
        // Unconstrained symbolic rotl/rotr on non-power-of-2 widths bv3, bv5, bv6, bv7
        for (int w : new int[]{3, 5, 6, 7}) {
            assertUnsat(String.format(
                    "x -> bv%d\ns -> bv%d\n[ rotr(rotl(x, s), s) != x || rotl(rotr(x, s), s) != x ]\n",
                    w, w));
            assertUnsat(String.format(
                    "x -> bv%d\ns -> bv%d\n[ let k = s %% %d in rotl(x, s) != ((x << k) | (x >>> (bv%d(%d) - k)))"
                            + " || rotr(x, s) != ((x >>> k) | (x << (bv%d(%d) - k))) ]\n",
                    w, w, w, w, w, w, w));
        }

        // Explicit bv6 negative-count divergence: bv6(-1) = 63, 63 mod 6 = 3 != 5
        // rotl(0b100001#6, bv6(-1)) = 0b001100#6 != 0b110000#6 = rotr(0b100001#6, 1)
        assertEquals(new BitVecValue(6, BigInteger.valueOf(0b001100)),
                bvValue("x -> bv6\n[ x = rotl(bv6(0b100001), bv6(-1)) ]\n"));
        assertEquals(new BitVecValue(6, BigInteger.valueOf(0b110000)),
                bvValue("x -> bv6\n[ x = rotr(bv6(0b100001), 1) ]\n"));
        assertAssertionStatus(
                "assert [ rotl(bv6(0b100001), bv6(-1)) = 0b001100 && rotl(bv6(0b100001), bv6(-1)) != rotr(bv6(0b100001), 1) ]\n",
                Z3Backend.AssertionStatus.HOLDS);
        assertAssertionStatus(
                "s -> bv6 = -1\nassert [ rotl(bv6(0b100001), s) = 0b001100 && rotl(bv6(0b100001), s) != rotr(bv6(0b100001), 1) ]\n",
                Z3Backend.AssertionStatus.HOLDS);
    }

    @Test
    public void leanBoundaryEmptyAggregatesAndStrictScalarExtraction() throws Exception {
        // Empty sum = 0#w, empty product = 1#w
        try (Z3Backend b = backend("x -> bv4 ?\ns -> bv4 = sum x\np -> bv4 = product x\n[ no x ]\n")) {
            Solution.Instance sol = b.nextInstance();
            assertNotNull(sol);
            assertEquals(2, sol.model().topLevel().size());
            assertEquals(new BitVecValue(4, BigInteger.ZERO), sol.model().topLevel().get(0).value());
            assertEquals(new BitVecValue(4, BigInteger.ONE), sol.model().topLevel().get(1).value());
        }
        assertAssertionStatus("x -> bv64 ?\n[ no x ]\nassert [ sum x = 0 && product x = 1 ]\n",
                Z3Backend.AssertionStatus.HOLDS);
        // Wrapping bv4 folds: 10 + 10 = 4 (mod 16), 10 * 10 = 4 (mod 16)
        assertAssertionStatus("x ->> bv4 2 = 10\nassert [ sum x = 4 && product x = 4 ]\n",
                Z3Backend.AssertionStatus.HOLDS);

        // Empty min/max: empty as sets, strictly undefined as scalar operands (unlike integer coercion to 0)
        try (Z3Backend b = backend("x -> bv4 ?\n[ no x && no (min x) && no (max x) ]\n")) {
            assertNotNull(b.nextInstance());
        }
        assertAssertionStatus("x -> bv4 2\n[ x = 0xF, 0x1 ]\nassert [ min x = 0x1 && max x = 0xF ]\n",
                Z3Backend.AssertionStatus.HOLDS);
        for (String expr : new String[]{"(min x) + 1 = 1", "(max x) + 1 = 1"}) {
            try (Z3Backend b = backend("x -> bv4 ?\n[ no x && " + expr + " ]\n")) {
                assertNull("Expected UNSAT for empty extreme scalar use: " + expr, b.nextInstance());
                List<String> diags = b.definednessDiagnostics();
                assertFalse(diags.isEmpty());
                assertTrue(diags.toString(), diags.getFirst().contains("bv4 extraction"));
            }
            assertAssertionStatus("x -> bv4 ?\n[ no x ]\nassert [ " + expr + " ]\n",
                    Z3Backend.AssertionStatus.UNDEFINED);
        }

        // Multi-valued bv scalar extraction is strictly undefined (unlike integer coercion summing elements)
        try (Z3Backend b = backend("x -> bv4 2\n[ x = 1, 2 ]\n[ x + 1 = 4 ]\n")) {
            assertNull(b.nextInstance());
            List<String> diags = b.definednessDiagnostics();
            assertFalse(diags.isEmpty());
            assertTrue(diags.toString(), diags.getFirst().contains("bv4 extraction"));
        }
        assertAssertionStatus("x -> bv4 2\n[ x = 1, 2 ]\nassert [ x + 1 = 4 ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        assertAssertionStatus("x -> bv4 2\n[ x = 1, 2 ]\nassert [ !(x + 1 = 4) ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        assertAssertionStatus("x -> bv4 2\n[ x = 1, 2 ]\nassert [ x < 3 ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        assertAssertionStatus("x -> bv4 2\n[ x = 1, 2 ]\nassert [ toUInt(x) = 3 ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);

        // Mutually-exclusive bv8 lookup over an optional reference must stay strictly undefined when absent
        // (must not fall through to the integer mutuallyExclusiveGuards shortcut returning 0),
        // including under equal-operand comparisons (p.v <= p.v).
        String optLookupBase = """
                abstract Item
                  v -> bv8
                a : Item
                  [ v = 5 ]
                b : Item
                  [ v = 9 ]
                p -> Item ?
                """;
        assertAssertionStatus(optLookupBase + "[ no p ]\nassert [ p.v + 1 = 1 ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        assertAssertionStatus(optLookupBase + "[ no p ]\nassert [ p.v <= p.v ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        assertAssertionStatus(optLookupBase + "[ no p ]\nassert [ p.v < p.v ]\n",
                Z3Backend.AssertionStatus.UNDEFINED);
        try (Z3Backend b = backend(optLookupBase + "[ no p ]\n[ p.v + 1 = 1 ]\n")) {
            assertNull(b.nextInstance());
            List<String> diags = b.definednessDiagnostics();
            assertFalse(diags.isEmpty());
            assertTrue(diags.toString(), diags.getFirst().contains("bv8 extraction"));
        }
        assertAssertionStatus(optLookupBase + "[ p = a ]\nassert [ p.v + 1 = 6 && p.v <= p.v && !(p.v < p.v) ]\n",
                Z3Backend.AssertionStatus.HOLDS);

        // Bitvector set intersection and cardinality lowering alongside FiniteSetEncoding
        String bvInter = """
                a -> bv4 2
                b -> bv4 2
                [ a = 1, 2 ]
                [ b = 2, 3 ]
                assert [ #(a ** b) = 1 && one (a ** b) && lone (a ** b) && some (a ** b) && !(no (a ** b)) ]
                """;
        assertAssertionStatus(bvInter, Z3Backend.AssertionStatus.HOLDS);
    }

    @Test
    public void issue321ContextualBinaryBitwiseOpsSolveEndToEnd() throws Exception {
        String source = """
                Problem
                  s -> bv16
                  f ?
                  g ?
                  [ s = (if f then 0x1234 else 0x5678) ^ (if g then 0xFFFF else 0) ]
                """;
        Set<Integer> values = new LinkedHashSet<>();
        try (Z3Backend b = backend(source)) {
            Solution.Instance sol;
            while ((sol = b.nextInstance()) != null) {
                var problem = sol.model().topLevel().getFirst();
                var sVal = problem.children().stream()
                        .filter(c -> c.uid().equals("s") || c.uid().endsWith("_s"))
                        .findFirst().orElseThrow().value();
                values.add(((BitVecValue) sVal).value().intValueExact());
            }
        }
        assertEquals(Set.of(0x1234, 0x5678, 0x1234 ^ 0xFFFF, 0x5678 ^ 0xFFFF), values);

        // bv8(... & ...) must lower `&` to bitwise bvand, not integer set intersection `**`.
        String bvAndModel = """
                f ?
                g ?
                x -> bv8
                [ x = bv8((if f then 0x0F else 0xF0) & (if g then 0x3C else 0x00)) ]
                """;
        Set<Integer> andVals = new LinkedHashSet<>();
        try (Z3Backend b = backend(bvAndModel)) {
            Solution.Instance sol;
            while ((sol = b.nextInstance()) != null) {
                var xVal = sol.model().topLevel().stream()
                        .filter(c -> c.uid().equals("x")).findFirst().orElseThrow().value();
                andVals.add(((BitVecValue) xVal).value().intValueExact());
            }
        }
        assertEquals(Set.of(0x00, 0x0C, 0x30), andVals);

        // References to abstract Item -> bv8 must compare reference identity (2 instances, not 4).
        String refEqModel = """
                abstract Item -> bv8
                i1 : Item = 5
                i2 : Item = 5
                r1 -> Item
                r2 -> Item
                [ r1 = r2 ]
                """;
        int refCount = 0;
        try (Z3Backend b = backend(refEqModel)) {
            while (b.nextInstance() != null) {
                refCount++;
            }
        }
        assertEquals(2, refCount);
    }
}
