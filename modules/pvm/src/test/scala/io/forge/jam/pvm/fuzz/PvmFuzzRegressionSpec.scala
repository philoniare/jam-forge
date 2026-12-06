package io.forge.jam.pvm.fuzz

import io.forge.jam.pvm.native_.PvmRecompiler

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PvmFuzzRegressionSpec extends AnyFlatSpec with Matchers with org.scalatest.BeforeAndAfterAll:

  override def afterAll(): Unit = rc.foreach(_.close())

  private lazy val rc: Option[PvmRecompiler] =
    if FuzzOracle.nativeSupported then Some(new PvmRecompiler(FuzzOracle.libPath.get)) else None

  "the fuzz regression corpus" should "parse" in {
    FuzzRegressions.cases.foreach(r => withClue(r.name) { r.blob shouldBe defined })
  }

  it should "read a zero-width jump table as |j| entries of value 0 (GP deblob with z = 0)" in {
    import io.forge.jam.pvm.program.{Deblob, ProgramBlob}
    def run(djumpTo: Int) =
      val prog = FProgram(Vector(FInstr(51, a = 0, x = djumpTo, lx = 1), FInstr(50, a = 0)), Vector(Tgt(0)), 0)
      val data = prog.jamBlob
      Deblob.isExactEncoding(data) shouldBe true
      Deblob.deblob(data, 0).map(_.jumpTable.toVector) shouldBe Some(Vector(0))
      val blob = ProgramBlob.fromCodeAndJumpTable(data, stackSize = 4096).get
      val v = new FuzzOracle(rc).runBlob(blob, Array.emptyByteArray, Vector.fill(13)(0L), 1000L, 0)
      withClue(v.report) { v.agrees shouldBe true }
      v
    run(2).reference.exitName shouldBe "oog"
    run(4).reference.exitName shouldBe "panic"
  }

  FuzzRegressions.cases.foreach { r =>
    it should s"agree on ${r.name}" in {
      assume(rc.isDefined, "the native recompiler is not available on this platform")
      val oracle = new FuzzOracle(rc)
      def check(): Unit =
        val v = r.run(oracle)
        withClue(v.report) { v.agrees shouldBe true }
      r.knownDivergence match
        case Some(_) => pendingUntilFixed(check())
        case None    => check()
    }
  }
