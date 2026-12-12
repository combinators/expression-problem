package org.combinators.ep.domain.math.systemJK    /*DD:LI:AI*/

import org.combinators.ep.domain.instances.DataTypeInstanceRep
import org.combinators.cogen.TestCase
import org.combinators.ep.domain.abstractions._
import org.combinators.ep.domain.instances.DataTypeInstance
import org.combinators.ep.domain.math.M0.{DoubleInst, Eval, LitInst}
import org.combinators.ep.domain.{Evolution, GenericModel}
import org.combinators.ep.domain.abstractions.{EqualsCompositeTestCase, EqualsTestCase}
import org.combinators.ep.domain.math.systemJ.J1.MultBy
import org.combinators.ep.domain.math.{M0, MathDomain}
import org.combinators.ep.domain.math.systemJ.J2
import org.combinators.ep.domain.math.systemJ.J2.{eqls, not_eqls, struct_not_eqls}
import org.combinators.ep.domain.math.systemJ.J3.{PrettyP, StringInst}
import org.combinators.ep.domain.math.systemJ.J5.{op_equals, op_not_equals}
import org.combinators.ep.domain.math.systemJ.J6.PowByTestCase
import org.combinators.ep.domain.math.systemK.K2.{Collect, ListDoubleInst, Simplify}

object J7 extends Evolution {
  override implicit def getModel: GenericModel = K2J6.getModel.evolve("j7", Seq(Inv), J2.isOps(Seq(Inv)))

  lazy val Inv: DataTypeCase = DataTypeCase.binary("Inv")(using MathDomain.getModel)

  def InvInst(left: DataTypeInstance, right: DataTypeInstance): DataTypeInstance =
    DataTypeInstance(Inv, Seq(DataTypeInstanceRep(left), DataTypeInstanceRep(right)))

  val invi: DataTypeInstance = InvInst(LitInst(3.0), LitInst(5.0))

  val invi_same_lhs: DataTypeInstance = InvInst(LitInst(3.0), LitInst(4.0))
  val invi_same_rhs: DataTypeInstance = InvInst(LitInst(4.0), LitInst(5.0))

  val all_instances: Seq[DataTypeInstance] = K2J6.all_instances ++ Seq(invi)
  val lhs: Seq[DataTypeInstance] = K2J6.lhs ++ Seq(invi_same_lhs) // changes on left hand side
  val rhs: Seq[DataTypeInstance] = K2J6.rhs ++ Seq(invi_same_rhs) // changes on right hand side

  override def allTests: Map[GenericModel, Seq[TestCase]] = allPastTests(K2J6)

  def tests: Seq[TestCase] = Seq(
    EqualsTestCase(getModel.baseDataType, invi, PrettyP, StringInst("(5.0/3.0)")),
    EqualsTestCase(getModel.baseDataType, invi, Eval, M0.DoubleInst(5.0 / 3.0)),

    EqualsCompositeTestCase(getModel.baseDataType, InvInst(LitInst(1.0), LitInst(5.0)), StringInst("5.0"), (Simplify, Seq.empty), (PrettyP, Seq.empty)),
    EqualsCompositeTestCase(getModel.baseDataType, InvInst(LitInst(-5.0), LitInst(5.0)), StringInst("-1.0"), (Simplify, Seq.empty), (PrettyP, Seq.empty)),
    EqualsCompositeTestCase(getModel.baseDataType, InvInst(LitInst(5.0), LitInst(5.0)), StringInst("1.0"), (Simplify, Seq.empty), (PrettyP, Seq.empty)),
    EqualsCompositeTestCase(getModel.baseDataType, InvInst(LitInst(3.0), LitInst(0.0)), StringInst("0.0"), (Simplify, Seq.empty), (PrettyP, Seq.empty)),
    EqualsCompositeTestCase(getModel.baseDataType, invi, StringInst("(5.0/3.0)"), (Simplify, Seq.empty), (PrettyP, Seq.empty)),

    // these are not possible in SOME EP implementations, because of 'equals' being used.
    //    EqualsTestCase(getModel.baseDataType, InvInst(LitInst(2.0), LitInst(4.0)), PowBy, DataTypeInstanceRep(PowerInst(InvInst(LitInst(2.0), LitInst(4.0)), LitInst(3.0))),
    //      DataTypeInstanceRep(LitInst(3.0))),
    //    EqualsTestCase(getModel.baseDataType, MultInst(LitInst(2.0), LitInst(4.0)), PowBy, DataTypeInstanceRep(PowerInst(MultInst(LitInst(2.0), LitInst(4.0)), LitInst(3.0))),
    //      DataTypeInstanceRep(LitInst(3.0))),
    //    EqualsTestCase(getModel.baseDataType, InvInst(LitInst(2.0), LitInst(4.0)), MultBy, DataTypeInstanceRep(MultInst(InvInst(LitInst(2.0), LitInst(4.0)), LitInst(6.0))),
    //      DataTypeInstanceRep(LitInst(6.0))),

    // do this instead
    EqualsCompositeTestCase(getModel.baseDataType, InvInst(LitInst(3.0), LitInst(6.0)), DoubleInst(6.0), (MultBy, Seq(DataTypeInstanceRep(LitInst(3.0)))), (Eval, Seq.empty)),

    EqualsTestCase(getModel.baseDataType, invi, Collect, ListDoubleInst(Seq(3.0, 5.0))),
    PowByTestCase(InvInst(LitInst(4.0), LitInst(2.0)), DataTypeInstanceRep(LitInst(4.0)), DoubleInst(0.5 * 0.5 * 0.5 * 0.5)),

  ) ++ eqls(all_instances) ++ not_eqls(all_instances) ++ struct_not_eqls(all_instances, lhs, rhs) ++ op_equals(all_instances) ++ op_not_equals(all_instances)
}
