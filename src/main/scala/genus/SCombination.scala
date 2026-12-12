// Copyright (c) 2021 EPITA Research and Development Laboratory
//
// Permission is hereby granted, free of charge, to any person obtaining
// a copy of this software and associated documentation
// files (the "Software"), to deal in the Software without restriction,
// including without limitation the rights to use, copy, modify, merge,
// publish, distribute, sublicense, and/or sell copies of the Software,
// and to permit persons to whom the Software is furnished to do so,
// subject to the following conditions:
//
// The above copyright notice and this permission notice shall be
// included in all copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
// EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
// MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
// NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
// LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
// OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
// WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

package genus

import RandomType._
import NormalForm._
import adjuvant.Adjuvant.{eql, findSimplifier, uniquify}
import genus.Types.{cmpTypeDesignators, compareSequence, createMemberFromPairs}

// The purpose of this class, SCombination, is to serve as a superclass
// of both SAnd and SOr, as there is quite a bit of common code between
// the two classes (SAnd and SOr).  In some cases factoring the code
// out means replacing SEmpty with STop, or vice versa, and
// replacing subtypep with supertypep, etc.
abstract class SCombination(val tds: SimpleTypeD*) extends SNode {
  def create(tds: Seq[SimpleTypeD]): SimpleTypeD

  def createDual(tds: Seq[SimpleTypeD]): SimpleTypeD

  val unit: SimpleTypeD
  val zero: SimpleTypeD

  // TODO, not sure what is the correct name for this function.
  //   it is the method which is b.subtypep(a) for SOr  equiv a.supertypep(b)
  //                         and a.subtypep(b) for SAnd equiv b.supertypep(a)
  def annihilator(a: SimpleTypeD, b: SimpleTypeD): Option[Boolean]

  def sameCombination(td: SimpleTypeD): Boolean = false

  def dualCombination(td: SimpleTypeD): Boolean = false

  def combinator[A](a:Seq[A],b:Seq[A]):Seq[A]
  def dualCombinator[A](a:Seq[A],b:Seq[A]):Seq[A]
  def comboFilter[A](seq:Seq[A], f:A=>Boolean):Seq[A]

  def conversion1(): SimpleTypeD = {
    // [co:trivial] (and) -> top,  (or) -> empty,  (and x) -> x,  (or x) -> x
    if (tds.isEmpty) {
      // (and) -> STop,  unit=STop,   zero=SEmpty
      // (or) -> SEmpty, unit=SEmpty,   zero=STop
      unit
      // (and A) -> A
      // (or A) -> A
    } else if (tds.tail.isEmpty)
      tds.head
    else
      this
  }

  def conversion2(): SimpleTypeD = {
    // [co:zero] (and A empty B) -> empty,  (or A top B) -> top
    if (tds.contains(zero))
      zero
    else
      this
  }

  def conversion3(): SimpleTypeD = {
    // [co:complement] (and A (not A)) -> empty,  (or A (not A)) -> top
    if (tds.exists(td => tds.contains(SNot(td))))
      zero
    else
      this
  }

  def conversion4(): SimpleTypeD = {
    // [co:unit] (and A top B) -> (and A B),  (or A empty B) -> (or A B)
    if (tds.contains(unit))
      create(tds.filterNot(_ == unit))
    else
      this
  }

  def conversion5(): SimpleTypeD = {
    // [co:duplicate] (and A B A) -> (and A B),  (or A B A) -> (or A B)
    create(adjuvant.Adjuvant.uniquify(tds))
  }

  def conversion6(): SimpleTypeD = {
    // [co:flatten] (and A (and B C)) -> (and A B C),  (or A (or B C)) -> (or A B C)
    if (!tds.exists(sameCombination))
      this
    else {
      create(tds.flatMap {
        case td: SCombination if sameCombination(td) => td.tds
        case x => Seq(x)
      })
    }
  }

  def conversion7(nf: Option[NormalForm]): SimpleTypeD = {
    // [co:distribute] convert to DNF or CNF, whichever is requested
    //   and: (and A (or B C)) -> (or (and A B) (and A C))   [DNF]
    //   or:  (or A (and B C)) -> (and (or A B) (or A C))   [CNF]
    toNf(nf)
  }

  def conversion8(): SimpleTypeD = {
    // [co:subtype_complement] A <: B:  (and A (not B)) -> empty,  (or B (not A)) -> top
    //   and: (and A (not B)) -> empty   if A <: B;  also written out: (and A (or (not B) (not C))) -> empty   if A <: B and A <: C
    //   or:  (or B (not A)) -> top   if A <: B;  also written out: (or C (and (not A) (not B))) -> top   if A <: C and B <: C
    // The complement may be written out: (or (and (not A) (not B)) C) is (or (not (or A B)) C), top if A and B are
    // within C, and dually.
    val negated: Seq[SimpleTypeD] = tds.flatMap {
      case SNot(b) => Seq(b)
      case d if dualCombination(d) && d.asInstanceOf[SCombination].tds.nonEmpty
        && d.asInstanceOf[SCombination].tds.forall(_.isInstanceOf[SNot]) =>
        Seq(create(d.asInstanceOf[SCombination].tds.map { case SNot(x) => x }))
      case _ => Seq()
    }
    tds.find(a => negated.exists(b => annihilator(a, b).contains(true))) match {
      case None => this
      case Some(_) => zero
    }
  }

  def conversion9(): SimpleTypeD = {
    // [co:drop_negation] (or (and A B C) (and A (not B) C)):  the clause with (not B) loses it,  and dually
    //   and: (and (or A B C) (or A (not B) C)) -> (and (or A B C) (or A C))
    //   or:  (or (and A B C) (and A (not B) C)) -> (or (and A B C) (and A C))
    // (A+B+C)(A+!B+C)(X) -> (A+B+C)(A+C)(X)  (later -> (A+C)(X))
    // ABC + A!BC + X -> ABC + AC + X

    // (A+B+!C)(A+!B+C)(A+!B+!C) -> (A+B+!C)(A+!B+C)(A+!C) ->
    // AB!C + A!BC + A!B!C -> AB!C + A!BC + A!C

    // (A+B+!C)(A+!B+C)(A+!B+!C) -> does not reduce to (A+B+!C)(A+!B+C)(A)
    // AB!C + A!BC + A!B!C -> does not reduce to AB!C + A!BC + A

    // find two elements (a,b) in the sequence tds for which
    //   a.tds and b.tds are the same except for one element a.tds(i) and b.tds(i)
    //   for which a.tds(i) = SNot(b.tds(i))
    // In this case remove the i'th element of b.tds.

    def findExceptional(td1:SCombination, td2:SCombination):Option[Int] = {
      // compare td1.tds vs td2.tds
      // if all the corresponding elements are the same
      //   except some x in tds2.tds corresponds to SNot(x) in tds1.tds
      //       E.g., (A+!B+C) vs (A+!B+!C)
      //         or     A!BC vs A!B!C
      //   then return Some(i) where i is the index of SNot(...),
      //      otherwise None.

      if (td1 == td2)
        None
      else if (td1.tds.size != td2.tds.size)
        None
      else {
        // compute the indices of the elements of td1.tds and td2.tds where
        //    the elements are different.  If we have exactly 1 difference,
        //    test whether it is SNot(x) vs x
        (0 until td1.tds.size).filter { i => td1.tds(i) != td2.tds(i) }
        match {
          case Seq(i) if td1.tds(i) == SNot(td2.tds(i)) => Some(i)
          case _ => None
        }
      }
    }
    val duals = tds.collect { case td: SCombination if dualCombination(td) => td }
    val outerArgs = tds.map {
      case td1: SCombination if dualCombination(td1) =>
        // search for td1,td2 such that td1.tds and td2.tds are same except
        //    the one has an td1 had SNot(x) and the td2 has x,
        //    in this case simply remove SNot(x) from td1
        duals.iterator.map(td2 => findExceptional(td1,td2))
          .collectFirst{case Some(i) => createDual(td1.tds.patch(i, Seq(), 1))}
          .getOrElse(td1)
      case td1 => td1
    }
    create(outerArgs)
  }

  def conversion10(): SimpleTypeD = {
    // [co:redundant_type] A <: B:  (and A B C) -> (and A C),  (or A B C) -> (or B C)
    // Operands may be equivalent, as Boolean and (member false true) are, and only one of them is kept.  Look at lists
    // of values first, so that the list is the one kept whichever was written first: other rules can filter it.
    val (lists, others) = tds.partition {
      case _: SLiteral => true
      case _ => false
    }
    (lists ++ others).find(sub => tds.exists { sup =>
      ((sub != sup)
        && annihilator(sub, sup).contains(true))
    }) match {
      case None => this
      case Some(sub) =>
        // throw away all proper superclasses of sub, i.e., keep everything that is not a superclass
        // of sub and also keep sub itself.   keep false and dont-know
        val keep = tds.filter(sup => sup == sub || !annihilator(sub, sup).contains(true))
        create(keep)
    }
  }

  def conversion11(): SimpleTypeD = {
    // [co:absorb] (or A (and (not A) B)) -> (or A B),  (or A (and A B)) -> A,  and dually
    //   and: (and A (or (not A) B)) -> (and A B),  (and A (or A B)) -> A
    //   or:  (or A (and (not A) B)) -> (or A B),  (or A (and A B)) -> A
    // A + A! B -> A + B
    // A + AB --> A
    // A + AB + C --> A + C
    // A + A! BX + Y = (A + BX + Y)
    // A + ABX + Y = (A + Y)

    // TODO need to look at these relations if A < B or B < A,
    //  I'm not yet sure what will happen, but I think there are some simplifications to be made
    val ao = tds.find(a =>
                        tds.exists {
                          case td: SCombination if dualCombination(td) =>
                            td.tds.exists {
                              case SNot(b) if a == b => true
                              case b if a == b => true
                              case _ => false
                            }
                          case _ => false
                        })
    ao match {
      case None => this
      case Some(a) =>
        create(
          tds.flatMap {
            case td: SCombination if sameCombination(td) => Seq(td)
            case td: SCombination if td.tds.contains(a) => Seq()
            case td: SCombination if td.tds.contains(SNot(a)) => Seq(createDual(td.tds.filterNot(_ == SNot(a))))
            case b => Seq(b)
          })
    }
  }

  def conversion12(): SimpleTypeD = {
    // [co:drop_complemented] (or (and A X B) (not X)) -> (or (and A B) (not X)),  and dually
    //   and: (and (or A X B) (not X)) -> (and (or A B) (not X))
    //   or:  (or (and A X B) (not X)) -> (or (and A B) (not X))
    // AXBC + !X = ABC + !X
    tds.find {
      case SNot(x) => tds.exists {
        case td: SCombination if dualCombination(td) => td.tds.contains(x)
        case _ => false
      }
      case _ => false
    } match {
      case Some(SNot(x)) => create(tds.map {
        case td: SCombination if dualCombination(td) => createDual(td.tds.filter(_ != x))
        case a => a
      })
      case _ => this
    }
  }

  def conversion13():SimpleTypeD = {
    // [co:merge_not_members] negated member lists:  and -> negated union,  or -> negated intersection
    //   and: (and (not (member 1 2)) (not (member 2 3))) -> (not (member 1 2 3))
    //   or:  (or (not (member 1 2)) (not (member 2 3))) -> (not (member 2))
    // multiple !member
    // SOr( x,!{-1,1},!{1,2,3,4})
    //   --> SOr(x,!{1})   // intersection of non-member
    // SAnd( x,!{-1,1},!{1,2,3,4})
    //   --> SOr(x,!{-1,1,2,3,4})   // union of non-member

    val notMembers = tds.collect{
      case nc@SNot(_:SLiteral)  => nc
    }
    if (notMembers.size <= 1)
      this
    else {
      val newNotMember = SNot(createMemberFromPairs(notMembers.map {
        case SNot(td:SLiteral) => td.xs
        case _ => throw new Exception("scalac is not smart enough to know this will never happen")
      }.reduce(dualCombinator[(SimpleTypeD,Any)])))

      create(uniquify(tds.map{
        case SNot(_:SLiteral) => newNotMember
        case td => td
      }))
    }
  }
  def conversion14():SimpleTypeD = {
    // [co:merge_members] member lists:  and -> intersection,  or -> union
    //   and: (and (member 1 2) (member 2 3)) -> (member 2)
    //   or:  (or (member 1 2) (member 2 3)) -> (member 1 2 3)
    val members = tds.collect{
      case m:SLiteral => m
    }
    if (members.size <= 1)
      this
    else {
      val newMember = createMemberFromPairs(members.map(_.xs).reduce(combinator[(SimpleTypeD, Any)]))

      create(uniquify(tds.map{
        case _:SLiteral => newMember
        case td => td
      }))
    }
  }

  def conversion15():SimpleTypeD = {
    // [co:member_and_not_member] (member X) with (not (member Y)):  and -> (member X-Y),  or -> (not (member Y-X))
    //   and: (and (member 1 2 3) (not (member 2))) -> (member 1 3)
    //   or:  (or (member 1 2) (not (member 2 3))) -> (not (member 3))
    // SAnd(X, member, not-member)
    // SOr(X, member,  not-member)
    def diffPairs(xs:Vector[(SimpleTypeD,Any)],ys:Vector[(SimpleTypeD,Any)]):Vector[(SimpleTypeD,Any)] = {
      xs.filter(x => !ys.contains(x))
    }
    val member = tds.collectFirst {
      case m: SLiteral => m
    }
    val notMember = tds.collectFirst {
      case SNot(m: SLiteral) => m
    }
    // Here we have a case for SAnd and SOr,
    //   ideally it should be treated in an OO way, but I'm
    //   not sure how to do it.
    (this,member,notMember) match {
      case (_:SAnd,Some(m),Some(n)) =>
        //    SAnd({1,2,3,a},SNot({1,2,3,b})
        // --> SAnd({a}                    )
        create(tds.flatMap {
          case SNot(n2: SLiteral) if eql(n2.xs, n.xs) => Seq()
          case m2:SLiteral if m2 == m=>
            Seq(createMemberFromPairs(diffPairs(m.xs,n.xs)))
          case td => Seq(td)
        })
      case (_:SOr,Some(m),Some(n)) =>
        //    SOr({1,2,3,a},SNot({1,2,3,b})
        // --> SOr(        ,SNot({b})
        create(tds.flatMap {
          case m2: SLiteral if eql(m2,m) => Seq()
          case SNot(n2: SLiteral) if n2 == n =>
            Seq(SNot(createMemberFromPairs(diffPairs(n.xs,m.xs))))
          case td => Seq(td)
        })
      case (_,_,_) => this
    }
  }

  def conversion16():SimpleTypeD = {
    // [co:prune_values] drop the listed values whose membership the other operands already decide
    //   and: (and Double (not (member 1.0 2.0 "a" "b"))) -> (and Double (not (member 1.0 2.0)))
    //   or:  (or Double (member 1.0 "a")) -> (or Double (= "a"))
    // Now (after conversions 13, 14, and 15, there is at most one SMember(...) and
    //   at most one SNot(SMember(...))

    // (and Double (not (member 1.0 2.0 "a" "b"))) --> (and Double (not (member 1.0 2.0)))

    val fewer: Seq[SimpleTypeD] = tds.flatMap {
      case _: SLiteral => Seq()
      case SNot(_: SLiteral) => Seq()
      case td => Seq(td)
    }
    // stricter in the case of SOr, but laxer in the case of SAnd
    val stricter:SimpleTypeD = create(fewer)
    def f(pair:(SimpleTypeD,Any)):Boolean = {
      stricter.typep(pair._2)
    }
    val newargs = tds.map {
      case m: SLiteral => createMemberFromPairs(comboFilter(m.xs, f))
      case SNot(m: SLiteral) => SNot(createMemberFromPairs(comboFilter(m.xs, f)))
      case td => td
    }
    create(newargs)
  }

  def conversion17():SimpleTypeD = {
    // [co:merge_clauses] (or (and A B) (and A (not B))) -> (or A A),  and dually
    //   and: (and (or A B) (or A (not B))) -> (and A A)
    //   or:  (or (and A B) (and A (not B))) -> (or A A)

    // A !B + A B --> A
    // (A + !B)(A + B) -> A
    def f(td:SCombination):SimpleTypeD = {
      if (!dualCombination(td))
        td
      else {
        //# e.g., SOr(SAnd(a,b,c...),...,SAnd(a,b,!c...))
        //# -->   SOr(SAnd(a,b),...SAnd(a,b,!c))
        val others = tds.collect {
          case c: SCombination if c != td && dualCombination(c) => c
        }

        def except_for(c: SimpleTypeD, tds1: Seq[SimpleTypeD], tds2: Seq[SimpleTypeD]): Boolean = {
          if (tds1.size != tds2.size)
            false
          else {
            val shorter = tds1.filter(x => x != c)
            c match {
              case SNot(s) => shorter == tds2.filter(x=> x != s)
              case _ =>
                val nc = SNot(c)
                shorter == tds2.filter(x => x != nc)
            }
          }
        }

        // is there an element, c, of the arglist of td and an x in others
        // such that x.tds has the same elements as td.tds
        // except that c is in td.tds and !c is in x.tds
        // or          !c is in td.tds and c is in x.tds
        // if so remove c or !c from td.tds
        td.tds.find(c =>
                      others.exists(x => except_for(c, td.tds, x.tds))
                    ) match {
          case None => td
          case Some(negated) => createDual(td.tds.filter(x => x != negated))
        }
      }
    }
    create(tds.map {
      case c: SCombination => f(c)
      case td => td
    })
  }

  // the list of values in the operand td, if it has the form which conversionD1 can use
  def valueList(td: SimpleTypeD): Option[SLiteral]

  // the inverse of valueList: the operand holding the list td
  def fromValueList(td: SimpleTypeD): SimpleTypeD

  def conversionD1(): SimpleTypeD = {
    // [co:member_only] (and (member ...) X) -> (member those in the whole and),  (or (not (member ...)) X) -> (not (member those in no operand))
    // Unlike co:prune_values, which keeps the other operands, only the list of values remains.
    tds.view.flatMap(valueList).headOption match {
      case Some(m) =>
        fromValueList(createMemberFromPairs(comboFilter(m.xs, (pair: (SimpleTypeD, Any)) => typep(pair._2))))
      case None => this
    }
  }

  // the types of which no two may be disjoint, or else the whole combination is its zero
  def disjointCandidates: Seq[SimpleTypeD]

  def conversionD3(): SimpleTypeD = {
    // [co:disjoint_pair] (and A B) -> empty,  (or (not A) (not B)) -> top,  if A and B are disjoint
    if (disjointCandidates.tails.exists(ts => ts.nonEmpty && ts.tail.exists(_.disjoint(ts.head).contains(true))))
      zero
    else
      this
  }



  def conversion98():SimpleTypeD = {
    // [co:sort] sort the operands
    //   and: (and C A B) -> (and A B C)
    //   or:  (or C A B) -> (or A B C)
    create(tds.sortWith(cmpTypeDesignators))
  }

  def conversion99(nf:Option[NormalForm]):SimpleTypeD = {
    // [co:operands] simplify each operand
    //   and: (and (or A A) B) -> (and A B)
    //   or:  (or (and A A) B) -> (or A B)
    create(tds.map(_.canonicalize(nf)))
  }

  def conversionFiniteType(): SimpleTypeD = {
    // [co:finite_type] a finite type or its negation keeps only the values the other operands leave open: (and Boolean (not (= true))) -> (= false)
    //   and: (and Boolean (not (= true))) -> (and (= false) (not (= true)))
    //   or:  (or (not Boolean) (= true)) -> (or (not (= false)) (= true))
    def isList(td: SimpleTypeD): Boolean = td match {
      case _: SLiteral => true
      case SNot(_: SLiteral) => true
      case _ => false
    }
    def isNegated(td: SimpleTypeD): Boolean = td match {
      case SNot(_) => true
      case _ => false
    }
    def rewrite(td: SimpleTypeD): Option[SimpleTypeD] = {
      val (negated, named) = td match {
        case SNot(s) => (true, s)
        case s => (false, s)
      }
      SCombination.finiteTypes.get(named).flatMap { values =>
        // Not the lists of values of the same sign as td: other rules merge those with what replaces td here, which
        // could give back the finite type, and so on forever.
        val others = tds.filter(x => x != td && !(isList(x) && isNegated(x) == negated))
        val kept = comboFilter(values, (v: Any) => create(others).typep(v))
        if (kept.size < values.size) {
          val member = Types.createMember(kept)
          Some(if (negated) SNot(member) else member)
        } else
          None
      }
    }
    tds.view.flatMap(td => rewrite(td).map(replacement => (td, replacement))).headOption match {
      case Some((td, replacement)) => create(tds.map(x => if (x == td) replacement else x))
      case None => this
    }
  }

  // the normal form of the other kind: CNF within an and, DNF within an or
  def toDualNf(td: SimpleTypeD): SimpleTypeD

  def conversion1063(): SimpleTypeD = {
    // [co:negated_combination] (and A (not (and B C))) -> (and A (or (not B) (not C))),  and dually
    //   and: (and A (not (and B C))) -> (and A (or (not B) (not C)))
    //   or:  (or A (not (or B C))) -> (or A (and (not B) (not C)))
    val search = tds.find {
      case SNot(c: SCombination) => sameCombination(c)
      case _ => false
    }
    search match {
      case Some(found) => create(tds.map(td => if (td == found) toDualNf(td) else td))
      case None => this
    }
  }

  // SCombination(tds: SimpleTypeD*)
  override def canonicalizeOnce(nf: Option[NormalForm] = None): SimpleTypeD = {
    findSimplifier(tag="SCombo", this, verbose=false, SCombination.ruleOrder.value(List[(String,() => SimpleTypeD)](
      "1" -> conversion1,
      "2" -> conversion2,
      "3" -> conversion3,
      "4" -> conversion4,
      "5" -> conversion5,
      "6" -> conversion6,
      "8" -> conversion8,
      "9" -> conversion9,
      "10" -> conversion10,
      "11" -> conversion11,
      "12" -> conversion12,
      "13" -> conversion13,
      "14" -> conversion14,
      "15" -> conversion15,
      "16" -> conversion16,
      "17" -> conversion17,
      "D1" -> conversionD1,
      "D3" -> conversionD3,
      "finite-type" -> conversionFiniteType,
      "1063" -> conversion1063,
      "98" -> conversion98,
      "99" -> (() => { conversion99(nf) }),
      // distribution comes last: its result depends on the operands it is given, so they must already be
      // simplified and sorted
      "7" -> (() => { conversion7(nf) })
      )))
  }

  // SCombination(tds: SimpleTypeD*)
  override def cmpToSameClassObj(td: SimpleTypeD): Boolean = {
    // this method is only called if td and this have exactly the same class
    if (this == td)
      false // sortWith requires returning false if A not < B, including the case that A == B.
    else td match {
      case sc: SCombination => compareSequence(this.tds, sc.tds)
      case _ => super.cmpToSameClassObj(td) // throws an exception
    }
  }

  def computeNf():SimpleTypeD = {
    // it turns out SAnd.compute_dnf and SOr.compute_cnf contain
    // the exact same code.  So I've factored that code here.
    //
    // convert SOr( x1, x2, SAnd(y1,y2,y3), x3, x4)
    //    --> td = SAnd(y1,y2,y3)
    // --> SAnd(SOr(x1,x2,  y1,  x3,x4),
    //          SOr(x1,x2,  y2,  x3,x4),
    //          SOr(x1,x2,  y3,  x3,x4),
    //     )
    // convert SAnd( x1, x2, SOr(y1,y2,y3), x3, x4)
    //    --> td = SOr(y1,y2,y3)
    // --> SOr(SAnd(x1,x2,  y1,  x3,x4),
    //          SAnd(x1,x2,  y2,  x3,x4),
    //          SAnd(x1,x2,  y3,  x3,x4),
    //     )
    tds.collectFirst{
      case c:SCombination if dualCombination(c) => c
    } match {
      case None => this
      case Some(td) => createDual(td.tds.map(y => create(tds.map(x => if (x == td) y else x))))
    }
  }


  override def leafTypes(): Set[SimpleTypeD] = {
    tds.toSet.flatMap((td:SimpleTypeD) => td.leafTypes())
  }

  override def searchReplaceDown(search: SimpleTypeD, replace: SimpleTypeD): SimpleTypeD = {
    create(tds.map(td => td.searchReplaceInType(search, replace)))
  }
}

object SCombination {
  // For tests: how to reorder the rules which canonicalizeOnce tries.  Normally they are left as written.
  type Rules = List[(String, () => SimpleTypeD)]
  val ruleOrder = new scala.util.DynamicVariable[Rules => Rules](rules => rules)

  // The values of each finite type.  Only a type which can never gain a value belongs in the table.
  val finiteTypes: Map[SimpleTypeD, Seq[Any]] = Map(SAtomic(classOf[Boolean]) -> Seq(false, true))
}
