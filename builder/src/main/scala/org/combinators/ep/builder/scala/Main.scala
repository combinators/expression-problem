package org.combinators.ep.builder.scala    /*DD:LD:AD*/

/**
 * To generate a single approach for a single stage in an Extension Graph, see [[DirectToDiskMain]]
 * which you can either modify directly in the editor and execute, or from the command line, type:
 *
 *   ```sbt "builder/runMain org.combinators.ep.builder.scala.codegen.DirectToDiskMain APPROACH EIP"```
 *
 * APPROACH is one of: functional, graphviz, oo, visitor, visitorSideEffect, extensibleVisitor
 *                     interpreter, coco, trivially, algebra
 *
 * NOTE: 'functional' is not, well, functional! Work continues on this paradigm in CoGen.
 *
 * EIP is one of the many designated stages:
 *
 *   D1,D2,D1D2,D3,I1,I2,J1,J2,J3,J4,J5,J6,K2J6,J7,J8,K1,K2,X1,X2,X3,X2X3,X4,A1,A1M3,A3M3I2,A3,C2,
 *   I2M3I1N1,M0,M1,M2,M2_M3,M3I1,M3W1,M4,M5,M6,M7,M7I2,M8,M9,N1,P1,Q1,V1,W1
 *
 * To generate all evolution stages for a single approach, see [[GenerateAllForOneApproach]]
 *
 *   ```sbt "builder/runMain org.combinators.ep.builder.scala.codegen.GenerateAllForOneApproach APPROACH"```
 *
 * If you omit the APPROACH argument, then "oo" is the default.
 *
 * To generate all evolution stages for all systems and approaches, see [[GenerateAll]]
 *
 *   ```sbt "builder/runMain org.combinators.ep.builder.scala.codegen.GenerateAll"```
 *
 * This will generate directories in target/ with names starting with "ep-scala"
 *
 * 4. To generate a quick validation for the latest stage in each system, see [[QuickValidation]]
 *
 *   ```sbt "builder/runMain org.combinators.ep.builder.scala.codegen.QuickValidation"```
 *
 *   This one is suitable to compile and confirm no errors as part of a CI/CD.
 */

import cats.effect.{ExitCode, IO, IOApp}
import org.apache.commons.io.FileUtils
import org.combinators.cogen.FileWithPathPersistable.*
import org.combinators.cogen.{Command, FileWithPath, FileWithPathPersistable}
import org.combinators.ep.approach.oo.{CoCoClean, ExtensibleVisitor, Interpreter, ObjectAlgebras, RuntimeDispatch, Traditional, TriviallyClean, Visitor, Visualize}
import org.combinators.ep.domain.Evolution
import org.combinators.ep.domain.math.{A1, A1M3, A1M3I2, A3, C2, I2M3I1N1, M0, M1, M2, M2_ABS, M3, M3I1, M3W1, M4, M5, M6, M7, M7I2, M8, M9, N1, P1, Q1, V1, W1}
import org.combinators.ep.domain.math.eips
import org.combinators.ep.domain.math.systemD.{D1, D1D2, D2, D3}
import org.combinators.ep.domain.math.systemI.{I1, I2}
import org.combinators.ep.domain.math.systemJ.{J1, J2, J3, J4, J5, J6}
import org.combinators.ep.domain.math.systemJK.{J7, J8, K2J6}
import org.combinators.ep.domain.math.systemK.{K1, K2}
import org.combinators.ep.domain.math.systemO.{O1, O1OA, O2, OA, OD1, OD2, OD3, OO1, OO2, OO3}
import org.combinators.ep.domain.math.systemX.{X1, X2, X2X3, X3, X4}
import org.combinators.ep.generator.ApproachImplementationProvider.WithParadigm
import org.combinators.ep.generator.{ApproachImplementationProvider, EvolutionImplementationProvider, TestImplementationProvider}
import org.combinators.ep.language.scala.codegen.{CodeGenerator, FullAST}
import org.combinators.ep.language.scala.ast.{FinalBaseAST, FinalNameProviderAST}
import org.combinators.ep.language.scala.ast.ffi.*
import org.combinators.ep.builder.scala.paradigm.ffi.*
import org.combinators.ep.domain.shape.{S0, S1, S2, eips => shapeEips}

import java.nio.file.{Path, Paths}

/**
 * Eventually encode a set of subclasses/traits to be able to easily specify (a) the variation; and (b) the evolution.
 */
class Main(choice:String, select:String) {
  val ast: FullAST & TreesAST = new FinalBaseAST
    with FinalNameProviderAST
    with FinalArithmeticAST
    with FinalArraysAST
    with FinalAssertionsAST
    with FinalBooleanAST
    with FinalConsoleAST
    with FinalEqualsAST
    with FinalExceptionsAST
    with FinalListsAST
    with FinalMapsAST
    with FinalOperatorExpressionsAST
    with FinalRealArithmeticOpsAST
    with FinalStringAST
    with FinalTreesAST
    with FinalUnitAST {
    val reificationExtensions = List(scalaTreesOps.treeReificationExtensions)
  }
  val generator: CodeGenerator[ast.type] = CodeGenerator(M0.getModel.base.name.toLowerCase, ast, ast.scalaTreesOps.treePrefixExcludes)

//  val treesInMethod: Trees.WithBase[generator.paradigm.type, generator.paradigm.MethodBodyContext] =
//    Trees[ast.type, generator.paradigm.type, ast.any.Method](generator.paradigm)(ast.scalaTreesOps.treeLibrary, (tpe, lookup) => {
//        for {
//          _ <- generator.paradigm.projectCapabilities.addTypeLookupForMethods(tpe, Command.lift(lookup))
//          _ <- generator.ooParadigm.projectCapabilities.addTypeLookupForClasses(tpe, Command.lift(lookup))
//          _ <- generator.ooParadigm.projectCapabilities.addTypeLookupForConstructors(tpe, Command.lift(lookup))
//        } yield ()
//      }
//    )
  
    val trees =
      Trees[ast.type, generator.paradigm.type](generator.paradigm, generator.ooParadigm,
        generator.methodRegistry, generator.constructorRegistry, generator.classRegistry)

  val functionalApproach: WithParadigm[generator.paradigm.type] = org.combinators.ep.approach.functional.Traditional[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.functional, generator.functionalControl.functionalControlInMethods)

  val ooApproach: WithParadigm[generator.paradigm.type] = Traditional[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm)

  val visitorApproach: Visitor.WithParadigm[generator.paradigm.type] = Visitor[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm, generator.parametricPolymorphism)(generator.generics)
  val visitorSideEffectApproach: Visitor.WithParadigm[generator.paradigm.type] = Visitor.withSideEffects[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.imperative.imperativeInMethods, generator.ooParadigm)
  val extensibleVisitorApproach: ExtensibleVisitor.WithParadigm[generator.paradigm.type] = ExtensibleVisitor[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm, generator.parametricPolymorphism)(generator.generics)
  val interpreterApproach: Interpreter.WithParadigm[generator.paradigm.type] = Interpreter[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm, generator.parametricPolymorphism)(generator.generics)

  val cocoCleanApproach: CoCoClean.WithParadigm[generator.paradigm.type] = CoCoClean[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm, generator.parametricPolymorphism)(generator.generics)
  val triviallyCleanApproach: TriviallyClean.WithParadigm[generator.paradigm.type] = TriviallyClean[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm)

  val dispatchApproach = RuntimeDispatch[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.imperative.imperativeInMethods, generator.strings.stringsInMethods, generator.exceptions.exceptionsInMethods, generator.ooParadigm)
  val algebraApproach: ObjectAlgebras.WithParadigm[generator.paradigm.type] = ObjectAlgebras[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm, generator.parametricPolymorphism)(generator.generics)

  val visualizeApproach: Visualize.WithParadigm[generator.paradigm.type] = Visualize[generator.syntax.type, generator.paradigm.type](generator.paradigm)(generator.nameProvider, generator.ooParadigm)

  // select one here
  val approach: ApproachImplementationProvider.WithParadigm[generator.paradigm.type] = choice match {
    case "functional" => functionalApproach
    case "graphviz" => visualizeApproach
    case "oo" => ooApproach
    case "visitor" => visitorApproach
    case "visitorSideEffect" => visitorSideEffectApproach
    case "extensibleVisitor" => extensibleVisitorApproach
    case "interpreter" => interpreterApproach
    case "coco" => cocoCleanApproach
    case "trivially" => triviallyCleanApproach
    case "dispatch" => dispatchApproach
    case "algebra" => algebraApproach

    case _ => ???
  }

  val evolutions: Seq[Evolution] = select match {
    case "M0" => Seq(M0)
    case "M1" => Seq(M0, M1)
    case "M2" => Seq(M0, M1, M2)
    case "M3" => Seq(M0, M1, M2, M3)
    case "M4" => Seq(M0, M1, M2, M3, M4)
    case "M5" => Seq(M0, M1, M2, M3, M4, M5)
    case "M6" => Seq(M0, M1, M2, M3, M4, M5, M6)
    case "M7" => Seq(M0, M1, M2, M3, M4, M5, M7)
    case "M7I2" => Seq(M0, M1, M2, M3, M4, M5, M7, I1, I2, M7I2)
    case "M8" => Seq(M0, M1, M2, M3, M4, M5, M7, I1, I2, M7I2, M8)
    case "M9" => Seq(M0, M1, M2, M3, M4, M5, M7, I1, I2, M7I2, M8, M9)

    case "I1" => Seq(M0, M1, M2, I1)
    case "A1" => Seq(M0, M1, M2, I1, A1)
    case "A1M3" => Seq(M0, M1, M2, M3, I1, A1, A1M3)
    case "A1M3I2" => Seq(M0, M1, M2, M3, I1, A1, A1M3, I2, A1M3I2)
    case "A3" => Seq(M0, M1, M2, M3, I1, A1, A1M3, I2, A1M3I2, A3)

    case "I2" => Seq(M0, M1, M2, I1, I2)

    case "O1" => Seq(M0, M1, M2, O1)
    case "OA" => Seq(M0, M1, M2, OA)
    case "O1OA" => Seq(M0, M1, M2, O1, OA, O1OA)
    case "O2" => Seq(M0, M1, M2, O1, O2)

    case "OD1" => Seq(M0, M1, M2, OD1)
    case "OD2" => Seq(M0, M1, M2, OD2)
    case "OD3" => Seq(M0, M1, M2, OD1, OD2, OD3)

    case "OO1" => Seq(M0, M1, M2, OO1)
    case "OO2" => Seq(M0, M1, M2, OO2)
    case "OO3" => Seq(M0, M1, M2, OO1, OO2, OO3)

    case "J1" => Seq(M0, J1)
    case "J2" => Seq(M0, J1, J2)
    case "J3" => Seq(M0, J1, J2, J3)
    case "K1" => Seq(M0, J1, J2, K1)
    case "K2" => Seq(M0, J1, J2, K1, K2)
    case "J4" => Seq(M0, J1, J2, J3, J4)
    case "J5" => Seq(M0, J1, J2, J3, J4, J5)
    case "J6" => Seq(M0, J1, J2, J3, J4, J5, J6)
    case "K2J6" => Seq(M0, J1, J2, K1, K2, J3, J4, J5, J6, K2J6)
    case "J7" => Seq(M0, J1, J2, K1, K2, J3, J4, J5, J6, K2J6, J7)
    case "J8" => Seq(M0, J1, J2, K1, K2, J3, J4, J5, J6, K2J6, J7, J8)

    case "W1" => Seq(M0, M1, W1)
    case "M3W1" => Seq(M0, M1, M2, M3, W1, M3W1)
    case "Q1" => Seq(M0, M1, M2, M3, W1, M3W1, Q1)
    case "C2" => Seq(M0, M1, M2, M3, W1, M3W1, Q1, C2)
    case "V1" => Seq(M0, M1, M2, M3, W1, M3W1, Q1, C2, V1)

    case "X1" => Seq(M0, X1)
    case "X2" => Seq(M0, X1, X2)
    case "X3" => Seq(M0, X1, X3)
    case "X2X3" => Seq(M0, X1, X2, X3, X2X3)
    case "X4" => Seq(M0, X1, X2, X3, X2X3, X4)

    case "N1" => Seq(M0, M1, M3, N1)
    case "M2_ABS" => Seq(M0, M1, M2, M2_ABS)
    case "M3I1" => Seq(M0, M1, M2, M3, I1, M3I1)
    case "I2M3I1N1" => Seq(M0, M1, M2, M3, I1, M3I1, I2, N1, I2M3I1N1)

    case "D1" => Seq(M0, M1, D1)
    case "D2" => Seq(M0, M1, D2)
    case "D1D2" => Seq(M0, M1, D1, D2, D1D2)
    case "D3" => Seq(M0, M1, D1, D2, D1D2, D3)

    case "S0" => Seq(S0)
    case "S1" => Seq(S0, S1)
    case "S2" => Seq(S0, S1, S2)
    case _ => ???
  }


  val m0_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M0(approach.paradigm)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val m1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M1(approach.paradigm)(m0_eip)(generator.doubles.arithmeticInMethods)
  val m2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M2(approach.paradigm)(m1_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val m3_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M3(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val m4_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M4.functional[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.lists.listsInMethods,
        generator.equality.equalsInMethods)
    } else {
      eips.M4.imperative[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip)(
        generator.imperative.imperativeInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.lists.listsInMethods,
        generator.equality.equalsInMethods)
    }

  val m5_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M5(approach.paradigm)(m4_eip)(generator.ints.arithmeticInMethods, trees.treesInMethods)
  val m6_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.M6(approach.paradigm)(m5_eip)(generator.equality.equalsInMethods, generator.booleans.booleansInMethods)
  val m7_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M7funct(approach.paradigm)(m6_eip)(
        generator.functional,
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.M7(approach.paradigm)(m6_eip)(
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods,
        generator.imperative.imperativeInMethods)
    }
  val i1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemI.I1funct(approach.paradigm)(m2_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.systemI.I1(approach.paradigm)(m2_eip)(
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods,
        generator.imperative.imperativeInMethods)
    }
  val i2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemI.I2(approach.paradigm)(i1_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.strings.stringsInMethods)

  val m7i2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M7I2.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m7_eip, i2_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods
      )
    } else {
      eips.M7I2.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m7_eip, i2_eip)(
        generator.imperative.imperativeInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods
      )
    }
  val m8_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M8.functional[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m7i2_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.M8.imperative[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m7i2_eip)(
        generator.imperative.imperativeInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    }

  val m9_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M9funct(approach.paradigm)(m8_eip)(generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods)
    } else {
      eips.M9(approach.paradigm)(m8_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.imperative.imperativeInMethods)
    }

  val a1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.A1(approach.paradigm)(i1_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val a1m3_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.A1M3(approach.paradigm)(m3_eip, a1_eip)(generator.strings.stringsInMethods)

  val a1m3i2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.A1M3I2(approach.paradigm)(a1m3_eip, i2_eip)(generator.strings.stringsInMethods)
  val a3_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.A3(approach.paradigm)(a1m3i2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val o1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.O1(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val oa_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OA(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods)
  val o1oa_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.O1OA(approach.paradigm)(o1_eip, oa_eip)
  val o2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.O2(approach.paradigm)(o1_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val od1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OD1(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val od2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OD2(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val od3_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OD3(approach.paradigm)(od1_eip, od2_eip)

  val oo1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OO1(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.strings.stringsInMethods)
  val oo2_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OO2(approach.paradigm)(m2_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.strings.stringsInMethods)
  val oo3_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    eips.systemO.OO3(approach.paradigm)(oo1_eip, oo2_eip)

  val j1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemJ.J1funct(approach.paradigm)(m0_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.systemJ.J1(approach.paradigm)(m0_eip)(
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods,
        generator.imperative.imperativeInMethods)
    }
  val j2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemJ.J2(approach.paradigm)(j1_eip)(generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.equality.equalsInMethods)
  val j3_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemJ.J3(approach.paradigm)(j2_eip)(generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.strings.stringsInMethods)
  val k1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
      eips.systemK.K1(approach.paradigm)(j2_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.booleans.booleansInMethods, generator.strings.stringsInMethods)
  val j4_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemJ.J4(approach.paradigm)(j3_eip)(generator.ints.arithmeticInMethods, trees.treesInMethods)
  val j5_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemJ.J5(approach.paradigm)(j4_eip)(generator.equality.equalsInMethods, generator.booleans.booleansInMethods)
  val j6_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemJ.J6funct(approach.paradigm)(j5_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.systemJ.J6(approach.paradigm)(j5_eip)(
        generator.doubles.arithmeticInMethods,
        generator.realDoubles.realArithmeticInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods,
        generator.imperative.imperativeInMethods)
    }

  val k2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemK.K2.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(k1_eip)(
        generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.strings.stringsInMethods, generator.lists.listsInMethods, generator.equality.equalsInMethods)
    } else {
      eips.systemK.K2.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(k1_eip)(
        generator.imperative.imperativeInMethods, generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.strings.stringsInMethods, generator.lists.listsInMethods, generator.equality.equalsInMethods)
    }

  val k2j6_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemJK.K2J6.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(j6_eip, k2_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.equality.equalsInMethods)
    } else {
      eips.systemJK.K2J6.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(j6_eip, k2_eip)(
        generator.imperative.imperativeInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.equality.equalsInMethods)
    }
  val j7_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemJK.J7.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(k2j6_eip)(
        generator.functionalControl.functionalControlInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.equality.equalsInMethods)
    } else {
      eips.systemJK.J7.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(k2j6_eip)(
        generator.imperative.imperativeInMethods,
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.equality.equalsInMethods)
    }

  val j8_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
  if (choice == "functional") {
    eips.systemJK.J8funct(approach.paradigm)(j7_eip)(generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods)
  } else {
    eips.systemJK.J8(approach.paradigm)(j7_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.imperative.imperativeInMethods)
  }

  val w1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.W1(approach.paradigm)(m1_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.strings.stringsInMethods)

  val m3w1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M3W1.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip, w1_eip)(
        generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    } else {
      eips.M3W1.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip, w1_eip)(
        generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    }
  val q1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.Q1(approach.paradigm)(m3w1_eip)(
      generator.ints.arithmeticInMethods,
      generator.realDoubles.realArithmeticInMethods,
      trees.treesInMethods, generator.strings.stringsInMethods)

  val c2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.C2.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(q1_eip)(
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.lists.listsInMethods,
        generator.equality.equalsInMethods)
    } else {
      eips.C2.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(q1_eip)(
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.strings.stringsInMethods,
        generator.lists.listsInMethods,
        generator.equality.equalsInMethods)
    }
  val v1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.V1.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(c2_eip)(
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    } else {
      eips.V1.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(c2_eip)(
        generator.doubles.arithmeticInMethods,
        generator.booleans.booleansInMethods,
        generator.equality.equalsInMethods,
        generator.strings.stringsInMethods)
    }

  val x1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemX.X1funct(approach.paradigm)(m0_eip)(generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    } else {
      eips.systemX.X1(approach.paradigm)(m0_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods, generator.imperative.imperativeInMethods)
    }
  val x2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemX.X2(approach.paradigm)(x1_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
  val x3_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemX.X3(approach.paradigm)(x1_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val x2x3_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemX.X2X3(approach.paradigm)(x2_eip, x3_eip)

  val x4_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemX.X4(approach.paradigm)(x2x3_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val m2_abs_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M2_ABS.functional[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m2_eip)(
        generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
    } else {
      eips.M2_ABS.imperative[approach.paradigm.type,ApproachImplementationProvider.WithParadigm](approach.paradigm)(m2_eip)(
        generator.imperative.imperativeInMethods, generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)
    }

  val m3i1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.M3I1.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip, i1_eip)(
        generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    } else {
      eips.M3I1.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(m3_eip, i1_eip)(
        generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    }

  val n1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.N1funct(approach.paradigm)(m3_eip)(generator.functional, generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    } else {
      eips.N1(approach.paradigm)(m3_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods, generator.imperative.imperativeInMethods)
    }

  val i2m3i1n1_eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.I2M3I1N1.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(i2_eip, m3i1_eip, n1_eip)(
        generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    } else {
      eips.I2M3I1N1.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(i2_eip, m3i1_eip, n1_eip)(
        generator.booleans.booleansInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
    }

  val d1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
  if (choice == "functional") {
    eips.systemD.D1funct(approach.paradigm)(m1_eip)(generator.functionalControl.functionalControlInMethods, generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods)
  } else {
    eips.systemD.D1(approach.paradigm)(m1_eip)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods, generator.equality.equalsInMethods, generator.strings.stringsInMethods, generator.imperative.imperativeInMethods)
  }
  val d2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemD.D2(approach.paradigm)(m1_eip)(generator.doubles.arithmeticInMethods)

  val d1d2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    if (choice == "functional") {
      eips.systemD.D1D2.functional[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(d1_eip, d2_eip)
    } else {
      eips.systemD.D1D2.imperative[approach.paradigm.type, ApproachImplementationProvider.WithParadigm](approach.paradigm)(d1_eip, d2_eip)
    }

  val d3_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    eips.systemD.D3(approach.paradigm)(d1d2_eip)(generator.doubles.arithmeticInMethods, generator.strings.stringsInMethods)

  val s0_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    shapeEips.S0(approach.paradigm)(generator.doubles.arithmeticInMethods, generator.realDoubles.realArithmeticInMethods,
      generator.booleans.booleansInMethods, generator.strings.stringsInMethods)

  val s1_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    shapeEips.S1(approach.paradigm)(s0_eip)(generator.doubles.arithmeticInMethods, generator.booleans.booleansInMethods)

  val s2_eip: EvolutionImplementationProvider[WithParadigm[approach.paradigm.type]] =
    shapeEips.S2(approach.paradigm)(s1_eip)(generator.doubles.arithmeticInMethods, generator.imperative.imperativeInMethods)

  val eip: EvolutionImplementationProvider[ApproachImplementationProvider.WithParadigm[approach.paradigm.type]] = select match {

    case "M0" => m0_eip
    case "M1" => m1_eip
    case "M2" => m2_eip
    case "M3" => m3_eip
    case "M4" => m4_eip
    case "M5" => m5_eip
    case "M6" => m6_eip
    case "M7" => m7_eip
    case "M7I2" => m7i2_eip
    case "M8" => m8_eip
    case "M9" => m9_eip

    case "I1" => i1_eip
    case "A1" => a1_eip
    case "A1M3" => a1m3_eip
    case "A1M3I2" => a1m3i2_eip
    case "A3" => a3_eip

    case "I2" => i2_eip
    case "O1" => o1_eip
    case "OA" => oa_eip
    case "O1OA" => o1oa_eip
    case "O2" => o2_eip

    case "OD1" => od1_eip
    case "OD2" => od2_eip
    case "OD3" => od3_eip

    case "OO1" => oo1_eip
    case "OO2" => oo2_eip
    case "OO3" => oo3_eip

    case "J1" => j1_eip
    case "J2" => j2_eip
    case "J3" => j3_eip
    case "K1" => k1_eip
    case "K2" => k2_eip
    case "J4" => j4_eip
    case "J5" => j5_eip
    case "J6" => j6_eip
    case "K2J6" => k2j6_eip
    case "J7" => j7_eip
    case "J8" => j8_eip

    case "W1" => w1_eip
    case "M3W1" => m3w1_eip
    case "Q1" => q1_eip
    case "C2" => c2_eip
    case "V1" => v1_eip

    case "X1" => x1_eip
    case "X2" => x2_eip
    case "X3" => x3_eip
    case "X2X3" => x2x3_eip
    case "X4" => x4_eip

    case "N1" => n1_eip
    case "M2_ABS" => m2_abs_eip
    case "M3I1" => m3i1_eip
    case "I2M3I1N1" => i2m3i1n1_eip

    case "D1" => d1_eip
    case "D2" => d2_eip
    case "D1D2" => d1d2_eip
    case "D3" => d3_eip

    case "S0" => s0_eip
    case "S1" => s1_eip
    case "S2" => s2_eip

    case _ => ???
  }

  def transaction[T](initialTransaction: T, addToTransaction: (T, String, () => Seq[FileWithPath]) => T): T = {
    evolutions.foldLeft(initialTransaction) { case (transaction, evolution) =>
      val impl =
        () => generator.paradigm.runGenerator {
          for {
            _ <- generator.enableDefaultFFIs()   // be sure to prepare all FFIs for typeLookUp and reify

            _ <- trees.treesInMethods.enable()
            _ <- trees.treesInClasses.enable()
            _ <- trees.treesInConstructors.enable()

            _ <- approach.implement(evolution.getModel, eip)
            _ <- approach.implement(
              evolution.allTests,
              TestImplementationProvider.defaultAssertionBasedTests(approach.paradigm)(generator.assertions.assertionsInMethods, generator.equality.equalsInMethods, generator.booleans.booleansInMethods, generator.strings.stringsInMethods)
            )
          } yield ()
        }
      addToTransaction(transaction, evolution.getModel.name, impl)
    }
  }

  val persistable = FileWithPathPersistable[FileWithPath]

  def directToDiskTransaction(targetDirectory: Path): IO[Unit] = {
    transaction[IO[Unit]](IO.unit, (transaction, evolutionName, files) => IO {
      print("Computing Files...")
      val computed = files()
      println("[OK]")
      if (targetDirectory.toFile.exists()) {
        print(s"Cleaning Target Directory ($targetDirectory)...")
        FileUtils.deleteDirectory(targetDirectory.toFile)
        println("[OK]")
      }
      print("Persisting Files...")
      computed.foreach(file => persistable.persistOverwriting(targetDirectory, file))
      println("[OK]")
    })
  }

  def runDirectToDisc(targetDirectory: Path): IO[ExitCode] = {
    for {
      _ <- directToDiskTransaction(targetDirectory)
    } yield ExitCode.Success
  }
}

trait Subselection extends IOApp {
  def approaches(args: List[String]): Seq[String]
  val evolutions: Seq[String]
  def target(args: List[String]): String

  override def run(args: List[String]): IO[ExitCode] = {
    val target = this.target(args)
    val results = approaches(args).foldLeft(IO.unit)((results, approach) => {
      val printApproach = IO {
        println("Generating " + approach + "...")
      }
      evolutions.foldLeft(results)((results, selection) => {
        val targetDirectory = Paths.get("target", target, approach, selection)
        val program: IO[Unit] = {
          for {
            _ <- IO {
              println("   " + selection)
            }
            _ <- results
            _ <- IO {
              print("Initializing Generator...")
            }
            main <- IO {
              new Main(approach, selection)
            }

            _ <- IO {
              println("[OK]")
            }
            _ <- main.runDirectToDisc(targetDirectory)
          } yield ()
        }
        for {
          _ <- printApproach
          _ <- program
        } yield ()

        // execute above as a stand-alone program

        // TBD:  Would be nice to launch 'sbt' in each of these generated directories
      })
    })

    for {
      _ <- results
      _ <- IO {
        print("DONE")
      }
    } yield ExitCode.Success
  }
}

object DirectToDiskMain extends IOApp {
  val targetDirectory: Path = Paths.get("target", "scala-out")

  def run(args: List[String]): IO[ExitCode] = {
    // "M9", "J8", "A3", "O1OA", "OD3", "OO3", "V1", "D3", "I2M3I1N1", "O2"
    val approach = if (args.isEmpty) "dispatch" else args.head // {coco, O1OA} fails
    if (approach == "exit") {
      sys.exit(0)
    }
    val selection = if (args.isEmpty || args.tail.isEmpty) "M0" else args.tail.head
    println("Generating " + approach + " for " + selection)
    val main = new Main(approach, selection)

    for {
      _ <- IO {
        print("Initializing Generator...")
      }
      main <- IO {
        main
      }

      _ <- IO {
        println("[OK]")
      }
      result <- main.runDirectToDisc(targetDirectory)
    } yield result
  }
}

/**
  * Generate ALL CODE.
  */
object GenerateAll extends IOApp {

  def run(args: List[String]): IO[ExitCode] = for {
    _ <- GenerateAllMain.run(List.empty)
    _ <- GenerateAllExtended.run(List.empty)
    _ <- GenerateAllThirdAlternate.run(List.empty)
    _ <- GenerateAllD1D2.run(List.empty)
    _ <- GenerateAllMerging.run(List.empty)
    r <- GenerateAllJ.run(List.empty)
  } yield r
}

/**
  * Generate ALL CODE just for one approach (as identified)
  */
object GenerateAllForOneApproach extends IOApp {

  def run(args: List[String]): IO[ExitCode] = {
    val approach = if (args.isEmpty) {
      List("coco")
    } else {
      args
    }

    for {
      _ <- GenerateAllMain.run(approach)
      _ <- GenerateAllExtended.run(approach)
      _ <- GenerateAllThirdAlternate.run(approach)
      _ <- GenerateAllD1D2.run(approach)
      _ <- GenerateAllMerging.run(approach)
      r <- GenerateAllJ.run(approach)
    } yield r
  }
}

object CICD extends Subselection {
  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("trivially", "oo", "visitor", "visitorSideEffect", "dispatch", "extensibleVisitor", "interpreter", "coco", "algebra")
  } else {
    args
  }

  def target(args: List[String]): String = "ep-scala-cicd"

  // just the first one
  val evolutions = Seq("M0", "M1")
}

object QuickValidation extends Subselection {

  // note that visitorSideEffect and dispatch are omitted from this validation.  VISITORSIDEEFFECT has a problem
  // with the test cases in that the methods become too long for the JavaVM and attempts to subdivide them fail
  // because visitorSideEffect needs to create visitor objects, and arbitrarily splitting test cases means that
  // they are not properly scoped and so the code fails to compile. DISPATCH is omitted because the inBetween
  // does not yet have exceptions.

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("trivially", "oo", "visitor", "extensibleVisitor", "interpreter", "coco", "algebra")
  } else {
    args
  }

  def target(args: List[String]): String = "ep-scala-quick"

  // latest in all system families
  val evolutions = Seq("M9", "J8", "A3", "O1OA", "OD3", "OO3", "V1", "D3", "I2M3I1N1", "O2")
}

object GenerateAllMain extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "M1", "M2", "M3", "M4", "M5", "M6", "M7", "M7I2", "M8", "M9", "I1", "A1", "A1M3", "A1M3I2", "A3", "I2",
    "O1", "O2", "OA", "O1OA", "OD1", "OD2", "OD3", "OO1", "OO2", "OO3")
}

object GenerateAllJ extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-j"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "J1", "J2", "J3", "K1", "K2", "J4", "J5", "J6", "K2J6", "J7", "J8")
}

object GenerateAllD1D2 extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-d1d2"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "M1", "D1", "D2", "D1D2", "D3")
}

object GenerateAllMerging extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-merging"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "M1", "M2", "I1", "I2", "N1", "M2_ABS", "M3", "M3I1", "I2M3I1N1")
}

object GenerateAllExtended extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-extended"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "M1", "M2", "M3", "W1", "M3W1", "Q1", "C2", "V1")
}

object GenerateAllThirdAlternate extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-third-alternate"
  } else {
    args.head
  }
  val evolutions = Seq("M0", "X1", "X2", "X3", "X2X3", "X4")
}

object GenerateShapes extends Subselection {

  def approaches(args: List[String]): Seq[String] = if (args.isEmpty) {
    Seq("oo", "visitor", "extensibleVisitor", "interpreter", "coco", "trivially", "algebra")
  } else {
    args
  }
  def target(args: List[String]): String = if (args.isEmpty) {
    "ep-scala-shapes"
  } else {
    args.head
  }
  val evolutions = Seq("S0", "S1", "S2")
}
