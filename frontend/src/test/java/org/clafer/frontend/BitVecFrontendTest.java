package org.clafer.frontend;

import java.math.BigInteger;
import java.util.List;
import org.clafer.alloy.AlloyGenerator;
import org.junit.Test;
import static org.junit.Assert.*;

public class BitVecFrontendTest {

    @Test
    public void bitVecTypeNameParsingAndFormatting() {
        assertTrue(BitVec.isTypeName("bv1"));
        assertTrue(BitVec.isTypeName("bv8"));
        assertTrue(BitVec.isTypeName("bv16"));
        assertTrue(BitVec.isTypeName("bv32"));
        assertTrue(BitVec.isTypeName("bv64"));
        assertTrue(BitVec.isTypeName("bv65"));
        assertTrue(BitVec.isTypeName("bv128"));
        assertFalse(BitVec.isTypeName("bv"));
        assertFalse(BitVec.isTypeName("bv0"));
        assertFalse(BitVec.isTypeName("bv08"));
        assertFalse(BitVec.isTypeName("bv-8"));
        assertFalse(BitVec.isTypeName("bv65537"));
        assertEquals("0x0a", BitVec.formatHex(BigInteger.TEN, 8));
        assertEquals("0xff", BitVec.formatHex(BigInteger.valueOf(-1), 8));
        assertEquals("0x00000000499602d2", BitVec.formatHex(BigInteger.valueOf(1234567890L), 64));
        assertTrue(BitVec.fits(BigInteger.valueOf(-128), 8));
        assertTrue(BitVec.fits(BigInteger.valueOf(255), 8));
        assertFalse(BitVec.fits(BigInteger.valueOf(256), 8));
        assertFalse(BitVec.fits(BigInteger.valueOf(-129), 8));
    }

    @Test
    public void lexerAndParserPrecedenceAndGoalDisambiguation() {
        String source = """
                x -> bv32
                y -> bv32
                [ (x - 0x0101_0101) & ~x & 0x8080_8080 = 0 ]
                [ x - 0x01010101 & ~x & 0x80808080 = 0 ]
                [ (x & y) + ((x ^ y) >>> 1) = (x | y) - ((x ^ y) >> 1) ]
                [ (x << 2 | y) = 0b1010_0101 ]
                [ let m = x & 0xF in rotr(x, m) = rotl(x, 32 - m) ]
                << minimize x >>
                << maximize (x >>> 1) >>
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());

        // Verify exact explicit IR round-trip via ExplicitPrinter -> ExplicitParser
        String printed = ExplicitPrinter.print(res.model(), false);
        ExplicitParser.Result reparsed = ExplicitParser.parse(printed);
        assertEquals(reparsed.diagnostics().toString(), List.of(), reparsed.diagnostics());
        assertEquals(printed, ExplicitPrinter.print(reparsed.model(), false));
    }

    @Test
    public void quantifierPipeAndDeprecatedAmpersandRemainUnambiguous() {
        String source = """
                abstract Item
                  v -> bv8
                a : Item
                b : Item
                [ all i : Item | i.v | 0x01 = 0xFF ]
                [ some a & Item ]
                [ a & Item = a ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
    }

    @Test
    public void largeUnsigned64BitAnd128BitLiteralsCompileCleanly() {
        String source = """
                a -> bv64 = 0x961C69FF0AEFD7E4
                b -> bv64 = 10816636949158156260
                c -> bv64 = -0x8000000000000000
                w -> bv128 = zext(a, 128) * zext(b, 128)
                [ a = b ]
                [ extract(w, 63, 0) = a * b ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
        String printed = ExplicitPrinter.print(res.model(), false);
        assertTrue(printed, printed.contains("bv64(0x961c69ff0aefd7e4)"));
        assertTrue(printed, printed.contains("bv64(0x8000000000000000)"));
        ExplicitParser.Result reparsed = ExplicitParser.parse(printed);
        assertEquals(reparsed.diagnostics().toString(), List.of(), reparsed.diagnostics());
    }

    @Test
    public void allBitVecOperationsTypeCheck() {
        String source = """
                a -> bv32
                b -> bv32
                n -> int
                [ bvand(a, b) = (a & b) ]
                [ bvor(a, b) = (a | b) ]
                [ bvxor(a, b) = (a ^ b) ]
                [ bvnot(a) = ~a ]
                [ shl(a, 3) = (a << 3) ]
                [ lshr(a, 3) = (a >>> 3) ]
                [ ashr(a, 3) = (a >> 3) ]
                [ udiv(a, b) = a / b ]
                [ urem(a, b) = a % b ]
                [ sdiv(a, b) != srem(a, b) ]
                [ ult(a, b) <=> a < b ]
                [ ule(a, b) <=> a <= b ]
                [ ugt(a, b) <=> a > b ]
                [ uge(a, b) <=> a >= b ]
                [ slt(a, b) || sle(a, b) || sgt(a, b) || sge(a, b) ]
                [ zext(a, 64) = bvconcat(bv32(0), a) ]
                [ sext(a, 64) != zext(a, 64) ]
                [ bvconcat(bv8(0x12), bv8(0x34), bv8(0x56), bv8(0x78)) = 0x12345678 ]
                [ extract(a, 15, 0) = bv16(0xABCD) ]
                [ toUInt(a) >= 0 && toSInt(a) = n ]
                [ bv32(n) = a ]
                [ a in 0x01, 0x02, 0x03 ]
                [ (if a = 0 then a else 1) = 1 ]
                """;
        ToIr.Result res = ToIr.toIr(source, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
    }

    @Test
    public void typeErrorsProduceClearDiagnostics() {
        // Width mismatch
        ToIr.Result mismatch = ToIr.toIr("a -> bv8\nb -> bv16\n[ a + b = 0 ]\n");
        assertFalse(mismatch.messages().isEmpty());
        assertTrue(mismatch.messages().toString(), mismatch.messages().getFirst().contains("width mismatch"));

        // Mixing bv and symbolic integer
        ToIr.Result mixed = ToIr.toIr("a -> bv32\nn -> int\n[ a + n = 0 ]\n");
        assertFalse(mixed.messages().isEmpty());
        assertTrue(mixed.messages().toString(), mixed.messages().getFirst().contains("Cannot mix bitvector bv32 with integer"));

        // Out of range literal
        ToIr.Result overflow = ToIr.toIr("a -> bv8\n[ a = 256 ]\n");
        assertFalse(overflow.messages().isEmpty());
        assertTrue(overflow.messages().toString(), overflow.messages().getFirst().contains("does not fit in bv8"));

        ToIr.Result underflow = ToIr.toIr("a -> bv8\n[ a = -129 ]\n");
        assertFalse(underflow.messages().isEmpty());
        assertTrue(underflow.messages().toString(), underflow.messages().getFirst().contains("does not fit in bv8"));

        // Invalid extract bounds
        ToIr.Result badExtract = ToIr.toIr("a -> bv8\n[ extract(a, 8, 0) = 0 ]\n");
        assertFalse(badExtract.messages().isEmpty());
        assertTrue(badExtract.messages().toString(), badExtract.messages().getFirst().contains("out of bounds"));

        // Shrinking zext
        ToIr.Result badZext = ToIr.toIr("a -> bv32\n[ zext(a, 16) = 0 ]\n");
        assertFalse(badZext.messages().isEmpty());
        assertTrue(badZext.messages().toString(), badZext.messages().getFirst().contains("extract"));

        // Untyped literal in bvconcat
        ToIr.Result badConcat = ToIr.toIr("a -> bv8\n[ bvconcat(a, 1) = 0 ]\n");
        assertFalse(badConcat.messages().isEmpty());
        assertTrue(badConcat.messages().toString(), badConcat.messages().getFirst().contains("explicit bitvector types"));

        // Reserved primitive type name as clafer name
        ToIr.Result badName = ToIr.toIr("bv32\n");
        assertFalse(badName.messages().isEmpty());
        assertTrue(badName.messages().toString(), badName.messages().getFirst().contains("keywords as names"));

        // Negative literal rotate/shift amounts are rejected (especially ambiguous on non-power-of-2 widths)
        ToIr.Result negRot = ToIr.toIr("x -> bv6\n[ rotl(x, -1) = 0 ]\n");
        assertFalse(negRot.messages().isEmpty());
        assertTrue(negRot.messages().toString(), negRot.messages().getFirst().contains("must be nonnegative"));

        ToIr.Result negShift = ToIr.toIr("x -> bv8\n[ (x << -1) = 0 ]\n");
        assertFalse(negShift.messages().isEmpty());
        assertTrue(negShift.messages().toString(), negShift.messages().getFirst().contains("must be nonnegative"));

        // Oversized untyped literal shift/rotate amounts report unsigned 0..(2^w - 1) range (not signed min)
        ToIr.Result bigShift = ToIr.toIr("x -> bv8\n[ (x << 256) = 0 ]\n");
        assertFalse(bigShift.messages().isEmpty());
        String bigShiftMsg = bigShift.messages().getFirst();
        assertTrue(bigShiftMsg, bigShiftMsg.contains("Shift amount 256")
                && bigShiftMsg.contains("does not fit in bv8")
                && bigShiftMsg.contains("0..255")
                && !bigShiftMsg.contains("-128"));

        ToIr.Result bigRot = ToIr.toIr("x -> bv8\n[ rotl(x, 256) = 0 ]\n");
        assertFalse(bigRot.messages().isEmpty());
        String bigRotMsg = bigRot.messages().getFirst();
        assertTrue(bigRotMsg, bigRotMsg.contains("Rotate amount 256")
                && bigRotMsg.contains("does not fit in bv8")
                && bigRotMsg.contains("0..255")
                && !bigRotMsg.contains("-128"));

        ToIr.Result bigShiftBv1 = ToIr.toIr("x -> bv1\n[ (x >> 2) = 0 ]\n");
        assertFalse(bigShiftBv1.messages().isEmpty());
        String bigShiftBv1Msg = bigShiftBv1.messages().getFirst();
        assertTrue(bigShiftBv1Msg, bigShiftBv1Msg.contains("0..1") && !bigShiftBv1Msg.contains("-1"));
    }

    @Test
    public void leanAuditAlignmentEdgeCases() {
        // 1. Signed temporal polarity on if (initially p) then slt(a, b) else sge(a, b) under negation
        String temporalIf = """
                p ?
                a -> bv8
                b -> bv8
                [ !(if (initially p) then slt(a, b) else sge(a, b)) ]
                """;
        ToIr.Result res = ToIr.toIr(temporalIf, ToIr.LetMode.CAPTURE);
        assertEquals(res.messages().toString(), List.of(), res.messages());
        Ir.Model core = ToCore.toCore(res.model(), span -> new Ir.Position("m.cfr", span.line(), span.column()), java.util.Set.of());
        String coreText = ExplicitPrinter.print(core, false);
        // Signed lowering expands formula-typed if-then-else with anchors into implications rather than classical
        assertFalse("if-then-else with anchored formula branches must lower with signed polarity:\n" + coreText,
                coreText.contains("if "));

        // 2. Shift-left before min(...) inside a goal and on an initializer RHS
        String goalAndInit = """
                a -> bv8
                b -> bv8
                c -> bv8
                d -> bv8 = bv8(1) << min (a, b)
                << minimize a << min (b, c) >>
                """;
        ToIr.Result resGoal = ToIr.toIr(goalAndInit, ToIr.LetMode.CAPTURE);
        assertEquals(resGoal.messages().toString(), List.of(), resGoal.messages());

        // 3. Whitespace-separated constraint with clafer named 'extract' followed by '(a = b)'
        String wsConstraint = """
                extract ?
                a -> int
                b -> int
                [ extract (a = b) ]
                """;
        ToIr.Result resWs = ToIr.toIr(wsConstraint, ToIr.LetMode.CAPTURE);
        assertEquals(resWs.messages().toString(), List.of(), resWs.messages());
    }

    @Test
    public void alloyReportsCleanUnsupportedDiagnostic() {
        ToIr.Result res = ToIr.toIr("x -> bv32\n[ x = 0x1234 ]\n");
        assertEquals(List.of(), res.messages());
        AlloyGenerator.UnsupportedModel err = assertThrows(AlloyGenerator.UnsupportedModel.class,
                () -> AlloyGenerator.translate(res.model(), res.scopes().orElseThrow().clafers(), 10, List.of()));
        assertTrue(err.getMessage(), err.getMessage().contains("bv32") && err.getMessage().contains("--backend z3"));
        assertTrue("Expected source span on Alloy unsupported diagnostic", err.span().isPresent());

        // Bitvector Ir.Call expressions without a bv reference declaration must also report a positioned --backend z3 error
        ToIr.Result callRes = ToIr.toIr("n -> int\n[ toUInt(bv8(n)) = 1 ]\n");
        assertEquals(callRes.messages().toString(), List.of(), callRes.messages());
        AlloyGenerator.UnsupportedModel callErr = assertThrows(AlloyGenerator.UnsupportedModel.class,
                () -> AlloyGenerator.translate(callRes.model(), callRes.scopes().orElseThrow().clafers(), 10, List.of()));
        assertTrue(callErr.getMessage(), callErr.getMessage().contains("toUInt") && callErr.getMessage().contains("--backend z3"));
        assertTrue("Expected source span on Alloy bitvector call diagnostic", callErr.span().isPresent());
        assertEquals(2, callErr.span().get().line());

        ToIr.Result ctorRes = ToIr.toIr("n -> int\n[ bv8(n) = bv8(n) ]\n");
        assertEquals(ctorRes.messages().toString(), List.of(), ctorRes.messages());
        AlloyGenerator.UnsupportedModel ctorErr = assertThrows(AlloyGenerator.UnsupportedModel.class,
                () -> AlloyGenerator.translate(ctorRes.model(), ctorRes.scopes().orElseThrow().clafers(), 10, List.of()));
        assertTrue(ctorErr.getMessage(), ctorErr.getMessage().contains("bv8") && ctorErr.getMessage().contains("--backend z3"));
        assertTrue("Expected source span on Alloy bitvector constructor diagnostic", ctorErr.span().isPresent());
        assertEquals(2, ctorErr.span().get().line());
    }

    @Test
    public void htmlAndModelJsonRenderBitVectors() {
        String source = "x -> bv64 = 0x1234\n[ rotl(x, 4) = ~x ]\n";
        ModelFiles files = ModelFiles.of("bv.cfr", source);
        ToIr.ResolvedModel[] captured = new ToIr.ResolvedModel[1];
        ToIr.Result res = ToIr.toIr(files, ToIr.LetMode.CAPTURE, m -> captured[0] = m);
        assertEquals(List.of(), res.messages());
        assertNotNull(captured[0]);
        String html = HtmlGenerator.render(res, true);
        assertTrue(html, html.contains("bv64") && html.contains("rotl"));
        String json = ModelJson.generate(captured[0], files, false);
        assertTrue(json, json.contains("bv64") && json.contains("0x0000000000001234"));

        // Goal containing arithmetic right shift must stay parenthesized in rendered HTML
        ToIr.Result goalRes = ToIr.toIr("x -> bv8\n<< minimize (x >> 1) >>\n", ToIr.LetMode.CAPTURE);
        assertEquals(List.of(), goalRes.messages());
        String goalHtml = HtmlGenerator.render(goalRes, true);
        assertTrue(goalHtml, goalHtml.contains("(<a href=\"#x\"><span class=\"reference\">x</span></a> &gt;&gt; 1)"));
    }

    @Test
    public void malformedHexAndBinaryLiteralsAreRejectedWithoutTokenSplitting() {
        // Even when a trailing letter matches a clafer in scope, malformed hex/binary must error cleanly
        for (String bad : new String[]{
                "x -> bv8\n[ x = 0x ]\n",
                "g ?\nx -> bv8\n[ x = 0x1g ]\n",
                "xGG ?\na -> bv8\n[ a = 0xGG ]\n",
                "x -> bv8\n[ x = 0x_1 ]\n",
                "x -> bv8\n[ x = 0x1_ ]\n",
                "x -> bv8\n[ x = 0x1__2 ]\n",
                "x -> bv8\n[ x = 0b ]\n",
                "x -> bv8\n[ x = 0b102 ]\n",
                "x -> bv8\n[ x = 0b_1 ]\n",
                "x -> bv8\n[ x = 0b1_ ]\n"
        }) {
            ToIr.Result res = ToIr.toIr(bad, ToIr.LetMode.CAPTURE);
            assertFalse("Expected diagnostic for: " + bad, res.messages().isEmpty());
            assertTrue("Expected literal diagnostic for: " + bad + ", got: " + res.messages(),
                    res.messages().stream().anyMatch(m -> m.contains("Invalid hexadecimal literal")
                            || m.contains("Invalid binary literal")));
        }

        // Explicit IR lexer rejects malformed hex/binary literals too
        for (String badExplicit : new String[]{
                "//# OPTIONS --explicit\n0..* x -> bv8 1..1 {}\n[x.dref = bv8(0x1g)]\n",
                "//# OPTIONS --explicit\n0..* x -> bv8 1..1 {}\n[x.dref = bv8(0b102)]\n",
                "//# OPTIONS --explicit\n0..* x -> bv8 1..1 {}\n[x.dref = bv8(0x)]\n"
        }) {
            ExplicitParser.Result res = ExplicitParser.parse(badExplicit);
            assertFalse("Expected explicit diagnostic for: " + badExplicit, res.diagnostics().isEmpty());
        }
    }

    @Test
    public void syntaxPrinterRoundTripsCallsGoalsAndUnionComArgs() {
        for (String model : new String[]{
                "x -> bv8\n[ x = bv8(0xff) ]\n",
                "x -> bv8\n[ rotl(x, 1) = 0x02 ]\n",
                "x -> bv16\n[ extract(x, 7, 0) = bv8(0x01) ]\n",
                "x -> bv8\n[ rotl(bv8(1), 2) = x ]\n",
                "x -> bv8\n<< minimize (x >> 1) >>\n",
                "a -> bv8 = 1\n<< minimize a >>\n",
                "x -> bv8\n[ rotl((x, 1), 2) = x ]\n"
        }) {
            ClaferParser.Result p1 = ClaferParser.parse(model);
            assertEquals(model + " -> " + p1.diagnostics(), List.of(), p1.diagnostics());
            String printed = SyntaxPrinter.print(p1.model());
            ClaferParser.Result p2 = ClaferParser.parse(printed);
            assertEquals("Failed to re-parse SyntaxPrinter output: " + printed + " -> " + p2.diagnostics(),
                    List.of(), p2.diagnostics());
            assertEquals("SyntaxPrinter round-trip changed AST for: " + model + "\nprinted: " + printed,
                    printed, SyntaxPrinter.print(p2.model()));
        }
    }

    @Test
    public void mismatchedBitVecReferenceTargetReportsDiagnostic() {
        ToIr.Result mismatch = ToIr.toIr("x -> bv8(1) ++ bv16(2)\n", ToIr.LetMode.CAPTURE);
        assertFalse("Expected width mismatch error for reference target", mismatch.messages().isEmpty());
        assertTrue(mismatch.messages().toString(), mismatch.messages().getFirst().contains("width mismatch"));

        ToIr.Result mixed = ToIr.toIr("x -> bv8(1) ++ \"hi\"\n", ToIr.LetMode.CAPTURE);
        assertFalse("Expected type error for mixed bv8/string reference target", mixed.messages().isEmpty());
        assertTrue(mixed.messages().toString(), mixed.messages().getFirst().contains("Cannot combine bitvector bv8"));
    }
}
