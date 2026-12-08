(* ::Package:: *)
(* RK5SixStageConstructor                                                 *)
(* Explicit six-stage order-five Runge--Kutta constructor and audit,       *)
(* companion to "Six-Stage Fifth-Order Runge--Kutta Methods: A Review and  *)
(* Algebraic Reconstruction" (T. E. Simos, Ch. Tsitouras).                 *)
(* Construction charts, rank-safe reconstruction, the exact Branch I       *)
(* witness, the restricted Radau census, the representative table and      *)
(* seven historical propagators.  All outputs A,b,c are reconstructed      *)
(* from free parameters, not read from preset tableaux.                    *)
(* Usage:  Get["RK5SixStageConstructor.wl"];                               *)
(*         RK5SixAllExamples[]["FailedTests"]      (* expected: {} *)      *)

(* Symbols such as Global`RK5SixButcherTableau, created by calling a        *)
(* function before the package was loaded, would shadow the package        *)
(* definitions and leave every call unevaluated.  Remove them first.       *)
Quiet[Remove["Global`RK5Six*"]];

BeginPackage["RK5SixStageConstructor`"];

RK5SixConstruct::usage = "RK5SixConstruct[<|\"Assumptions\"->flags,\"FreeParameters\"->parameters|>] constructs and certifies an exact RK5 tableau on an implemented chart.";
RK5SixOrderResiduals::usage = "RK5SixOrderResiduals[A,b,c] gives all 17 order-five residuals in the standard rooted-tree order; the paper groups them by algebraic structure.";
RK5SixExample::usage = "RK5SixExample[] verifies the three original endpoint charts.";
RK5SixExtendedExamples::usage = "RK5SixExtendedExamples[] verifies five original and extended charts.";
RK5SixRadauExamples::usage = "RK5SixRadauExamples[] verifies Radau closed-form identities, coincident-node, and rank-two constructions.";
RK5SixRadauExceptionalExamples::usage = "RK5SixRadauExceptionalExamples[] verifies the exceptional Radau families.";
RK5SixBranchIWitness::usage = "RK5SixBranchIWitness[] reconstructs and certifies an exact Branch I method (c6!=1, b1!=1/9, distinct nodes, all weights nonzero) with coefficients in Q(Sqrt[3089]).";
RK5SixRadauGroebnerExclusion::usage = "RK5SixRadauGroebnerExclusion[c] returns True when the reduced polynomial system of a restricted Radau word has reduced Groebner basis {1} (no complex solution, both orientations at once).";
RK5SixRadauExtraWitness::usage = "RK5SixRadauExtraWitness[c] reconstructs one of twenty exact Radau tableaux (ten word types, two orientations) and checks all order conditions.";
RK5SixHistoricalExamples::usage = "RK5SixHistoricalExamples[] constructs seven historical fifth-order propagators from free parameters and compares five of them exactly with published coefficients.";
RK5SixTableRepresentatives::usage = "RK5SixTableRepresentatives[] rebuilds every row of the paper's table of representative branch data from exact (c,b,v,w,x) and certifies all 17 order conditions, row sums and the displayed invariants.";
RK5SixTableRow::usage = "RK5SixTableRow[name] certifies one row of the representative table (names as in the paper, e.g. \"II\", \"V-C2\").";
RK5SixJacobianRankAt::usage = "RK5SixJacobianRankAt[A,b] gives the exact rank of the 17-by-21 Jacobian of the order conditions at (A,b).";
RK5SixJacobianRankAtBranchI::usage = "RK5SixJacobianRankAtBranchI[] gives the exact Jacobian rank (expected 17, local dimension 4) at the Branch I witness.";
RK5SixEndpointIdentities::usage = "RK5SixEndpointIdentities[] checks exactly, on six reconstructed tableaux, the identities used in the proof of the endpoint theorem c6=1 <=> D(1), the equivalence itself, and Delta=p3 z4-p4 z3 != 0.";
RK5SixFiveStageCounterexample::usage = "RK5SixFiveStageCounterexample[] gives an exact five-stage order-four method with c5=1 and b^T(A+C-I) != 0.";
RK5SixAllExamples::usage = "RK5SixAllExamples[] runs the exact regression suite.";
RK5SixRankSafeReconstruct::usage = "RK5SixRankSafeReconstruct[<|\"c\"->c,\"b\"->b,\"v\"->v,\"w\"->w|>] uses exact rank-compatible affine reconstruction.";
RK5SixJacobianRankAtButcher236a::usage = "RK5SixJacobianRankAtButcher236a[] computes the exact order-condition Jacobian rank at the classical Butcher RK(6,5) 236a tableau.";
RK5SixRadauWordAudit::usage = "RK5SixRadauWordAudit[orientation, opts] certifies 38 exact exclusions and 16 exact realizations. Set \"SearchUnresolved\" -> True for an optional quantified search on any word left undecided.";
RK5SixRadauFullAudit::usage = "RK5SixRadauFullAudit[opts] audits both orientations of the 54 Radau node words.";
RK5SixRadauWords::usage = "RK5SixRadauWords[orientation] gives the 54 node words for that orientation.";
RK5SixRadauAdditionalWitness::usage = "RK5SixRadauAdditionalWitness[c] reconstructs four additional exact Radau tableaux of word types xxyx, xyxx, yxyx, yyxx and checks all order conditions.";
RK5SixD1GeneralChart::usage = "RK5SixD1GeneralChart[<|...|>] reconstructs a high-precision fifth-order core on the general D(1) branch, with c2,c3,c4,c5,b2,a43 and a quadratic root choice.";
RK5SixButcherTableau::usage = "RK5SixButcherTableau[] interactively asks for internal C(2)/C(3), D(1), c6=1, or Radau conditions and free parameters. RK5SixButcherTableau[<|\"Assumptions\"->flags,\"FreeParameters\"->pars|>] reconstructs directly from specified assumptions. Returns the native Wolfram Language list {b,A,c}, or a noncoverage message; no method-name lookup is used.";
RK5SixRadauCertifyWord::usage = "RK5SixRadauCertifyWord[c,opts] applies exact certificates: the analytic exclusions of the paper and exact realization tableaux. Options: \"GroebnerCheck\" -> True adds the Groebner basis computation as an independent check; \"SearchUnresolved\" -> True allows time-bounded real solving.";

RK5SixRevisionChecks::usage = "RK5SixRevisionChecks[] checks exactly: the scalar test for c6!=1 needs Delta_W Delta_V != 0 (chi=0 alone is not sufficient); a family with c6=1 on which Cassity's matrix K has rank 2; a three-parameter family on the Radau word xxyx with fibre tangent dimension 3; and the tangent dimensions of the strata at the table representatives.";
RK5SixStratumTangentDimension::usage = "RK5SixStratumTangentDimension[A,b,cons] gives 21 minus the exact rank of the Jacobian of the 17 order conditions augmented by the constraints cons[A,b,c] at (A,b).";
RK5SixCassityK::usage = "RK5SixCassityK[A,c] gives Cassity's 4x3 matrix M_2205 (Kroshko's (3.27b) coefficient matrix).";
Begin["`Private`"];

Clear[
 RK5SixZeroQ, RK5SixOrderResiduals, RK5SixConstruct,
 RK5SixExample, RK5SixJacobianRankAtButcher236a
];
(* Exact algebraic zero certification: never use PossibleZeroQ as proof. *)
RK5SixZeroQ[x_] := Module[{u=Cancel[Together[x]],rr},
 If[TrueQ[u===0],Return[True]];
 If[NumericQ[u] && FreeQ[u,_Real],
  rr=Quiet[Check[RootReduce[u],$Failed]];
  If[rr===$Failed,Return[False]];
  Return[TrueQ[rr===0] || TrueQ[Cancel[Together[rr]]===0]]
 ];
 TrueQ[FullSimplify[u==0]]
];

RK5SixOrderResiduals[a_List,b_List,c_List] := Module[
 {ac,ac2,ac3,a2c},
 ac=a.c; ac2=a.(c^2); ac3=a.(c^3); a2c=a.ac;
 {
  Total[b]-1, b.c-1/2, b.(c^2)-1/3, b.ac-1/6,
  b.(c^3)-1/4, (b c).ac-1/8, b.ac2-1/12, b.a2c-1/24,
  b.(c^4)-1/5, (b c^2).ac-1/10, (b c).ac2-1/15,
  (b c).a2c-1/30, b.(ac^2)-1/20, b.ac3-1/20,
  b.(a.(c ac))-1/40, b.(a.ac2)-1/60, b.(a.a2c)-1/120
 }
];

RK5SixConstruct[input_Association] := Module[
 {assumptions,pars,chart,p,s,q,r,h,c,b,weights,ids,V,
  G4,G5,V3,V4,S3,S4,mat,rhs,other,h53,h54,v,w,
  a=ConstantArray[0,{6,6}],residuals,checks,failed,
  required,missing,extra,actualFree,c2test,c3test,d1test,
  c2Flag,c3Flag,d1Flag,endFlag},
 assumptions=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 If[!AssociationQ[assumptions]||!AssociationQ[pars],
  Return[Failure["InputType",<|
   "Message"->"Assumptions and FreeParameters must be associations."|>]]];
 c2Flag=Lookup[assumptions,"C2",False];
 c3Flag=Lookup[assumptions,"C3",False];
 d1Flag=Lookup[assumptions,"D1",False];
 endFlag=Lookup[assumptions,"C6EqualsOne",False];
 If[!And@@(MemberQ[{True,False},#]& /@
     {c2Flag,c3Flag,d1Flag,endFlag}),
  Return[Failure["BooleanFlags",<|
   "Message"->"C2, C3, D1 and C6EqualsOne must be True or False."|>]]];
 If[TrueQ[endFlag]&&!TrueQ[d1Flag],
  Return[Module[{routed,ans},
   routed=Join[input,<|"Assumptions"->
      Join[assumptions,<|"D1"->True|>]|>];
   ans=RK5SixConstruct[routed];
   If[AssociationQ[ans],
    Join[ans,<|"Assumptions"->assumptions,
     "SelectionNote"->"D(1) follows from c6=1 and was not independently imposed."|>],ans]
  ]]];
 (* For a six-stage fifth-order method, D(1) and c6=1 are equivalent.
    False denotes a relation that was not imposed, not its negation. *)
 If[TrueQ[d1Flag]&&!TrueQ[endFlag],
  Return[Module[{routed,ans},
   routed=Join[input,<|"Assumptions"->
      Join[assumptions,<|"C6EqualsOne"->True|>]|>];
   ans=RK5SixConstruct[routed];
   If[AssociationQ[ans],
    Join[ans,<|"Assumptions"->assumptions,
     "SelectionNote"->"c6=1 follows from D(1), although the endpoint switch was not imposed."|>],ans]
  ]]];
 If[!TrueQ[c2Flag]||!TrueQ[d1Flag]||!TrueQ[endFlag],
  Return[RK5SixExtendedChart[input]]];
 chart=If[TrueQ[c3Flag],"C3",
  If[KeyExistsQ[pars,"c3"],"GeneralC2D1","RepeatedNodeC2D1"]];
 required=Switch[chart,
  "C3",{"c2","c4","c5"},
  "GeneralC2D1",{"c2","c3","c4","c5","a43"},
  _,{"c2","c4","c5","a43"}];
 missing=Complement[required,Keys[pars]];
 If[missing=!={},Return[Failure["MissingParameters",<|
  "Chart"->chart,"Required"->required,"Missing"->missing|>]]];
 extra=Complement[Keys[pars],required];
 If[extra=!={},Return[Failure["UnexpectedParameters",<|
   "Chart"->chart,"Required"->required,"Unexpected"->extra|>]]];
 If[!TrueQ[And@@(RK5SixExactInputQ /@ Lookup[pars,required])],
  Return[Failure["ExactRealParameters",<|
   "Message"->"All parameters must be exact real numeric constants (rational or algebraic)."|>]]];
 p=pars["c2"];q=pars["c4"];r=pars["c5"];
 Switch[chart,
  "C3",s=3p/2;h=2q^2(2q-3p)/(9p^2);,
  "GeneralC2D1",s=pars["c3"];h=pars["a43"];,
  "RepeatedNodeC2D1",s=p;h=pars["a43"]
 ];
 If[!RK5SixZeroQ[p] &&
    And@@(!RK5SixZeroQ[#]& /@ {s,q,r,1-s,1-q,1-r,s-q,s-r,q-r}) ,
  Null,
  Return[Failure["SingularNodes",<|
   "Message"->"Require c2!=0 and five distinct quadrature nodes 0,c3,c4,c5,1.",
   "Nodes"->{0,p,s,q,r,1}|>]]
 ];
 c={0,p,s,q,r,1};
 ids={1,3,4,5,6};
 (* Degree zero is the all-ones row: never evaluate 0^0. *)
 V=Prepend[Table[c[[ids]]^k,{k,1,4}],
   ConstantArray[1,Length[ids]]];
 weights=Together[LinearSolve[V,Table[1/(k+1),{k,0,4}],ZeroTest->RK5SixZeroQ]];
 b=ReplacePart[ConstantArray[0,6],Thread[ids->weights]];
 If[RK5SixZeroQ[b[[6]]],Return[Failure["LastWeightZero",<|
  "Message"->"This chart requires b6!=0."|>]]];
 G4=b[[4]](q-1);G5=b[[5]](r-1);
 V3=p s/2;V4=p q/2;S3=s(s-p);S4=q(q-p);
 mat={{G5 V3,G5 V4},{G5 S3,G5 S4}};
 If[RK5SixZeroQ[Det[mat]],
  Return[Failure["LinearChartSingular",<|
   "Message"->"The chart minor vanishes; a separate rank branch is required.",
   "Nodes"->c,"Weights"->b|>]]];
 rhs={-p/48-G4 V3 h,(5p-2)/120-G4 S3 h};
 other=Together[LinearSolve[mat,rhs,ZeroTest->RK5SixZeroQ]];
 {h53,h54}=other;
 v={0,-p^2/2,0,0,0,0};w=ConstantArray[0,6];
 a[[2,1]]=p;
 a[[3,2]]=(s^2/2+v[[3]])/p;
 a[[4,3]]=h;
 a[[4,2]]=(q^2/2+v[[4]]-s h)/p;
 a[[5,4]]=h54;a[[5,3]]=h53;
 a[[5,2]]=(r^2/2+v[[5]]-s h53-q h54)/p;
 a[[6,5]]=b[[5]](1-r)/b[[6]];
 a[[6,4]]=(b[[4]](1-q)-b[[5]] h54)/b[[6]];
 a[[6,3]]=(b[[3]](1-s)-b[[4]] h-b[[5]] h53)/b[[6]];
 a[[6,2]]=(b[[2]](1-p)-b[[3]]a[[3,2]]-
            b[[4]]a[[4,2]]-b[[5]]a[[5,2]])/b[[6]];
 Do[a[[i,1]]=c[[i]]-Total[a[[i,2;;i-1]]],{i,3,6}];
 a=Map[Together,a,{2}];
 residuals=Together /@ RK5SixOrderResiduals[a,b,c];
 c2test=Together[(a.c-c^2/2)[[3;;6]]];
 c3test=Together[(a.(c^2)-c^3/3)[[3;;6]]];
 d1test=Together[b.a+b(c-1)];
 checks=<|
  "RowSums"->And@@(RK5SixZeroQ/@(a.ConstantArray[1,6]-c)),
  "OrderFive17"->And@@(RK5SixZeroQ/@residuals),
  "C2"->And@@(RK5SixZeroQ/@c2test),
  "D1"->And@@(RK5SixZeroQ/@d1test),
  "C3IfRequested"->If[TrueQ[c3Flag],
     And@@(RK5SixZeroQ/@c3test),True],
  "C6EqualsOne"->RK5SixZeroQ[c[[6]]-1]
 |>;
 failed=Keys[Select[checks,!TrueQ[#]&]];
 actualFree=If[chart==="C3",3,If[chart==="GeneralC2D1",5,4]];
 <|
  "AllExact"->(failed=={}),"FailedTests"->failed,
  "Chart"->chart,"NumberOfFreeParameters"->actualFree,
  "ParameterNames"->required,"FreeParameters"->KeyTake[pars,required],
  "Assumptions"->assumptions,"ActualSimplifyingAssumptions"-><|
   "C2"->checks["C2"],
   "C3"->And@@(RK5SixZeroQ/@c3test),
   "D1"->checks["D1"]|>,"Tests"->checks,
  "A"->a,"b"->b,"c"->c,"v"->v,"w"->w,
  "SeventeenResiduals"->residuals,"C3Residuals"->c3test
 |>
];

RK5SixExample[] := Module[{k,gen,third},
 k=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->True,"C3"->False,"D1"->True,
    "C6EqualsOne"->True|>,
  "FreeParameters"-><|
    "c2"->1/4,"c4"->1/2,"c5"->3/4,"a43"->1/2|>|>];
 gen=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->True,"C3"->False,"D1"->True,
    "C6EqualsOne"->True|>,
  "FreeParameters"-><|
    "c2"->1/6,"c3"->1/3,"c4"->2/3,"c5"->4/5,
    "a43"->2/5|>|>];
 third=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->True,"C3"->True,"D1"->True,
    "C6EqualsOne"->True|>,
  "FreeParameters"-><|"c2"->1/7,"c4"->3/4,"c5"->5/6|>|>];
 <|"AllExact"->And@@(TrueQ[#]& /@ {k["AllExact"],
   gen["AllExact"],third["AllExact"]}),
   "Butcher236a"->k,"GeneralC2D1"->gen,"C3"->third|>
];

(* Example: *)
(* Get["RK5SixStageConstructor.wl"]; *)
(* data = RK5SixExample[]; data["AllExact"] *)
(* result = data["Butcher236a"]; result["A"] // MatrixForm; *)


(* ======================================================================= *)
(* Two additional exact generic algebraic charts.                        *)
(*                                                                         *)
(* Chart ND: C(2) is imposed, D(1) is NOT imposed, c6 != 1.              *)
(* Input c2,c3,c5,c6. Compatibility fixes                                *)
(*       c4 = c3 / (2 (5 c3^2 - 4 c3 + 1)).                              *)
(* The selected quadrature support is {0,c3,c4,c5,c6}; b2=0.            *)
(*                                                                         *)
(* Chart NC: D(1) is imposed, C(2) is NOT imposed, c6 = 1.              *)
(* Input c2,c3,c4,v3,a43. The nonzero v3 produces C(2) violation.        *)
(* The quadratic deviation condition fixes                                *)
(* c5 = 3 (10 c3 c4-5 c3-5 c4+3) /                                *)
(*      (5 (14 c3 c4-6 c3-6 c4+3)).                                     *)
(* Both charts are valid only on their certified nonsingular domains;     *)
(* singular inputs are diagnosed, not silently discarded.                *)
(* ======================================================================= *)

Clear[RK5SixExtendedChart,RK5SixExtendedExamples,RK5SixMomentRows,
 RK5SixRebuildA,RK5SixExactInputQ,RK5SixDistinctQ];

RK5SixMomentRows[c_List,ids_List,degree_Integer?NonNegative] :=
 Prepend[Table[c[[ids]]^k,{k,1,degree}],
  ConstantArray[1,Length[ids]]];
RK5SixDistinctQ[z_List] := And@@Flatten[
 Table[!RK5SixZeroQ[z[[i]]-z[[j]]],{i,1,Length[z]},
  {j,i+1,Length[z]}]];
RK5SixExactInputQ[z_] := NumericQ[z] && FreeQ[z,_Real] &&
 TrueQ[Element[z,Reals]] && TrueQ[Element[z,Algebraics]];

RK5SixRebuildA[c_List,b_List,v_List,w_List,h_List] := Module[
 {a=ConstantArray[0,{6,6}],p,s,q,r,t,a43,a53,a54},
 {p,s,q,r,t}=c[[2;;6]];
 {a43,a53,a54}=h;
 a[[2,1]]=p;
 a[[3,2]]=(s^2/2+v[[3]])/p;
 a[[4,3]]=a43;
 a[[4,2]]=(q^2/2+v[[4]]-s a43)/p;
 a[[5,4]]=a54;a[[5,3]]=a53;
 a[[5,2]]=(r^2/2+v[[5]]-s a53-q a54)/p;
 a[[6,5]]=(b[[5]](1-r)+w[[5]])/b[[6]];
 a[[6,4]]=(b[[4]](1-q)+w[[4]]-b[[5]]a54)/b[[6]];
 a[[6,3]]=(b[[3]](1-s)+w[[3]]-
              b[[4]]a43-b[[5]]a53)/b[[6]];
 a[[6,2]]=(b[[2]](1-p)+w[[2]]-
             b[[3]]a[[3,2]]-b[[4]]a[[4,2]]-
             b[[5]]a[[5,2]])/b[[6]];
 Do[a[[i,1]]=c[[i]]-Total[a[[i,2;;i-1]]],{i,3,6}];
 Map[Together,a,{2}]
];

RK5SixExtendedChart[input_Association] := Module[
 {flags,pars,hasC2,hasC3,hasD1,end,chart,required,missing,extra,
  p,s,q,r,t,z,h0,den,ids,V,b,weights,wi,wm,wt,v,w,
  vc,vm,others,W4,W5,G4,G5,V3,V4,S3,S4,M,rhs,
  rank,rankAug,coords,red,a,order,c2res,c3res,d1res,
  checks,failed,actual,systemCheck,c},
 flags=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 If[!AssociationQ[flags]||!AssociationQ[pars],
  Return[Failure["InputType",<|
   "Message"->"Assumptions and FreeParameters must be Associations."|>]]];
 {hasC2,hasC3,hasD1,end}=Lookup[flags,
   {"C2","C3","D1","C6EqualsOne"},False];
 If[!TrueQ[And@@(MemberQ[{True,False},#]& /@ {hasC2,hasC3,hasD1,end})],
  Return[Failure["BooleanFlags",<|
   "Message"->"All simplifying-assumption switches must be True or False."|>]]];
 If[!hasC2&&!hasD1&&!end&&!hasC3,
  Return[RK5SixRadauNoBoth[input]]];
 chart=Which[
  hasC2&&!hasD1&&!end&&!hasC3,"C2WithoutD1",
  !hasC2&&hasD1&&end&&!hasC3,"D1WithoutC2",
  True,"NotImplemented"];
 If[chart==="NotImplemented",
  Return[Failure["ChartNotImplemented",<|
   "Message"->"Implemented charts include C2=True,D1=False,c6!=1; C2=False,D1=True,c6=1; C2=False,D1=False,c6!=1 (Radau). D1 follows from c6=1. The complete general solver for arbitrary free nodes is not implemented.",
   "RequestedAssumptions"->flags|>]]];
 required=If[chart==="C2WithoutD1",
   {"c2","c3","c5","c6"},
   {"c2","c3","c4","v3","a43"}];
 missing=Complement[required,Keys[pars]];
 If[missing=!={},Return[Failure["MissingParameters",<|
   "Required"->required,"Missing"->missing|>]]];
 extra=Complement[Keys[pars],required];
 If[extra=!={},Return[Failure["UnexpectedParameters",<|
   "Required"->required,"Unexpected"->extra|>]]];
 If[!TrueQ[And@@(RK5SixExactInputQ/@Lookup[pars,required])],
  Return[Failure["ExactRealParameters",<|
   "Message"->"Supply exact real numbers (fractions or algebraic numbers), not floating-point values or unevaluated symbols."|>]]];
 p=pars["c2"];s=pars["c3"];
 If[RK5SixZeroQ[p],Return[Failure["C2Zero",<|
   "Message"->"c2 must be nonzero for an order-five six-stage method."|>]]];
 If[chart==="C2WithoutD1",
  r=pars["c5"];t=pars["c6"];
  den=2(5 s^2-4 s+1);
  If[RK5SixZeroQ[den],Return[Failure["NodeRelationSingular",<||>]]];
  q=Together[s/den];
  If[RK5SixZeroQ[t-1],Return[Failure["EndpointRestriction",<|
   "Message"->"This chart requires c6!=1."|>]]];
  ,
  q=pars["c4"];z=pars["v3"];h0=pars["a43"];
  den=5(14 s q-6 s-6 q+3);
  If[RK5SixZeroQ[den],Return[Failure["NodeRelationSingular",<||>]]];
  r=Together[3(10 s q-5 s-5 q+3)/den];t=1;
 ];
 c={0,p,s,q,r,t};ids={1,3,4,5,6};
 If[!RK5SixDistinctQ[c[[ids]]],
  Return[Failure["CoincidentQuadratureNodes",<|
   "Message"->"The five selected quadrature nodes 0,c3,c4,c5,c6 must be distinct in these generic charts.",
   "Nodes"->c|>]]];
 V=RK5SixMomentRows[c,ids,4];
 weights=Together[LinearSolve[V,Table[1/(k+1),{k,0,4}],ZeroTest->RK5SixZeroQ]];
 b=ReplacePart[ConstantArray[0,6],Thread[ids->weights]];
 If[RK5SixZeroQ[b[[6]]],Return[Failure["LastWeightZero",<|
   "Message"->"This reconstruction chart requires b6!=0."|>]]];
 If[chart==="C2WithoutD1",
  v={0,-p^2/2,0,0,0,0};
  wi={1,3,4,5};wt=b[[6]](t-1);
  wm=RK5SixMomentRows[c,wi,3];
  If[RK5SixZeroQ[Det[wm]],
   Return[Failure["AdjointMomentSingular",<||>]]];
  w=ReplacePart[ConstantArray[0,6],
    Join[Thread[wi->Together[LinearSolve[wm,
      -wt Table[If[k==0,1,t^k],{k,0,3}],ZeroTest->RK5SixZeroQ]]],{6->wt}]];
  ,
  (* The deviation moments, for v3 specified, form a 3x3 system. *)
  If[Or@@(RK5SixZeroQ/@b[[{3,4,5,6}]]),
   Return[Failure["ZeroSupportWeight",<|
    "Message"->"The C2-free chart requires b3,b4,b5,b6 nonzero."|>]]];
  vm=Table[b[[j]] If[k==0,1,c[[j]]^k],
    {k,0,2},{j,{4,5,6}}];
  vc=Table[-b[[3]] z If[k==0,1,s^k],{k,0,2}];
  others=Together[LinearSolve[vm,vc,ZeroTest->RK5SixZeroQ]];
  v={0,-p^2/2,z,Sequence@@others};
  w=ConstantArray[0,6];
 ];
 W4=w[[4]]+b[[4]](1-t);W5=w[[5]]+b[[5]](1-t);
 G4=b[[4]](q-t);G5=b[[5]](r-t);
 V3=v[[3]]+p s/2;V4=v[[4]]+p q/2;
 S3=s(s-p);S4=q(q-p);
 M={{W4 V3,W5 V3,W5 V4},{G4 V3,G5 V3,G5 V4},
   {W4 S3,W5 S3,W5 S4},{G4 S3,G5 S3,G5 S4}};
 rhs={p(1-t)/12,p(3-4t)/48,(1-t)(1-2p)/12,
      (8-15p-10t(1-2p))/120};
 rank=MatrixRank[M,ZeroTest->RK5SixZeroQ];
 rankAug=MatrixRank[Join[M,Transpose[{rhs}],2],ZeroTest->RK5SixZeroQ];
 If[rank!=rankAug,
  Return[Failure["IncompatibleNodes",<|
   "Message"->"The four reconstruction equations are inconsistent.",
   "RankM"->rank,"RankAugmented"->rankAug,
   "Nodes"->c,"Weights"->b|>]]];
 If[chart==="C2WithoutD1",
  If[rank!=3,Return[Failure["SingularLinearChart",<|
    "Message"->"A rank-deficient 4x3 chart requires a different pivot choice.",
    "RankM"->rank,"Nodes"->c|>]]];
  red=RowReduce[Join[M,Transpose[{rhs}],2],ZeroTest->RK5SixZeroQ];
  coords=Together[red[[1;;3,4]]];
  ,
  If[rank!=2||RK5SixZeroQ[Det[M[[{2,4},{2,3}]]]],
   Return[Failure["SingularLinearChart",<|
    "Message"->"The selected endpoint minor is singular.",
    "RankM"->rank,"Nodes"->c|>]]];
  coords=Prepend[Together[LinearSolve[M[[{2,4},{2,3}]],
      rhs[[{2,4}]]-M[[{2,4},1]] h0,ZeroTest->RK5SixZeroQ]],h0];
 ];
 a=RK5SixRebuildA[c,b,v,w,coords];
 systemCheck=Together[M.coords-rhs];
 order=Together/@RK5SixOrderResiduals[a,b,c];
 c2res=Together[(a.c-c^2/2)[[3;;6]]];
 c3res=Together[(a.(c^2)-c^3/3)[[3;;6]]];
 d1res=Together[b.a+b(c-1)];
 actual=<|
  "C2"->And@@(RK5SixZeroQ/@c2res),
  "C3"->And@@(RK5SixZeroQ/@c3res),
  "D1"->And@@(RK5SixZeroQ/@d1res)|>;
 checks=<|
  "RowSums"->And@@(RK5SixZeroQ/@
    (a.ConstantArray[1,6]-c)),
  "OrderFive17"->And@@(RK5SixZeroQ/@order),
  "LinearSystem"->And@@(RK5SixZeroQ/@systemCheck),
  "Quadrature"->And@@Table[
    RK5SixZeroQ[b.If[k==0,ConstantArray[1,6],c^k]-1/(k+1)],
    {k,0,4}],
  "DeviationMoments"->And@@Table[
    RK5SixZeroQ[b.(v If[k==0,ConstantArray[1,6],c^k])],
    {k,0,2}],
  "DeviationSquare"->RK5SixZeroQ[b.(v^2)],
  "AdjointMoments"->And@@Table[
    RK5SixZeroQ[w.If[k==0,ConstantArray[1,6],c^k]],
    {k,0,3}],
  "AdjointDeviation"->And@@Table[
    RK5SixZeroQ[w.(v If[k==0,ConstantArray[1,6],c^k])],
    {k,0,1}],
  "C2IfRequested"->If[hasC2,actual["C2"],True],
  "D1IfRequested"->If[hasD1,actual["D1"],True],
  "C3IfRequested"->If[hasC3,actual["C3"],True],
  "EndpointIfRequested"->If[end,RK5SixZeroQ[t-1],True]
 |>;
 failed=Keys[Select[checks,!TrueQ[#]&]];
 <|
  "AllExact"->(failed=={}),"FailedTests"->failed,
  "Chart"->chart,"NumberOfFreeParameters"->Length[required],
  "ParameterNames"->required,"FreeParameters"->KeyTake[pars,required],
  "Assumptions"->flags,"ActualSimplifyingAssumptions"->actual,
  "Tests"->checks,"A"->a,"b"->b,"c"->c,"v"->v,"w"->w,
  "RankM"->rank,"RankAugmented"->rankAug,"Nullity"->3-rank,
  "ReconstructionCoordinates"->coords,
  "SeventeenResiduals"->order,"C2Residuals"->c2res,
  "C3Residuals"->c3res,"D1Residuals"->d1res
 |>
];

(* Regression tests for old and new charts. Execute after loading. *)
RK5SixExtendedExamples[] := Module[{old,nod,noc,tests},
 old=RK5SixExample[];
 nod=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->True,"C3"->False,
     "D1"->False,"C6EqualsOne"->False|>,
  "FreeParameters"-><|
     "c2"->1/5,"c3"->3/8,"c5"->4/5,"c6"->1/2|>|>];
 noc=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->False,"C3"->False,
     "D1"->True,"C6EqualsOne"->True|>,
  "FreeParameters"-><|
    "c2"->1/6,"c3"->2/5,"c4"->3/4,
    "v3"->1/100,"a43"->1/4|>|>];
 tests=<|
  "OriginalThreeCharts"->TrueQ[old["AllExact"]],
  "WithoutD1"->AssociationQ[nod]&&TrueQ[nod["AllExact"]],
  "WithoutC2"->AssociationQ[noc]&&TrueQ[noc["AllExact"]],
  "NoD1ActuallyNonzero"->AssociationQ[nod]&&
      !TrueQ[nod["ActualSimplifyingAssumptions"]["D1"]],
  "NoC2ActuallyNonzero"->AssociationQ[noc]&&
      !TrueQ[noc["ActualSimplifyingAssumptions"]["C2"]]
 |>;
 <|
  "AllExact"->And@@Values[tests],"Tests"->tests,
  "FailedTests"->Keys[Select[tests,!TrueQ[#]&]],
  "Old"->old,"WithoutD1"->nod,"WithoutC2"->noc
 |>
];


(* -------------------------------------------------------------------- *)
(* USER GUIDE (all values are exact rational numbers)                   *)
(*                                                                      *)
(* Get[SystemDialogInput["FileOpen"]];                                  *)
(* audit=RK5SixExtendedExamples[];                                      *)
(* {audit["AllExact"],audit["FailedTests"]}  => {True,{}}                *)
(*                                                                      *)
(* (A) C(2) without D(1): 4 free parameters.                            *)
(* out=RK5SixConstruct[<|                                              *)
(*  "Assumptions"-><|"C2"->True,"C3"->False,                           *)
(*    "D1"->False,"C6EqualsOne"->False|>,                                *)
(*  "FreeParameters"-><|"c2"->1/5,"c3"->3/8,                           *)
(*    "c5"->4/5,"c6"->1/2|>|>];                                         *)
(* out["A"]//MatrixForm; out["b"]; out["c"]; out["AllExact"];            *)
(*                                                                      *)
(* (B) D(1) without C(2): 5 free parameters.                            *)
(* out=RK5SixConstruct[<|                                              *)
(*  "Assumptions"-><|"C2"->False,"C3"->False,                          *)
(*    "D1"->True,"C6EqualsOne"->True|>,                                  *)
(*  "FreeParameters"-><|"c2"->1/6,"c3"->2/5,"c4"->3/4,                 *)
(*    "v3"->1/100,"a43"->1/4|>|>];                                      *)
(* out["A"]//MatrixForm; out["b"]; out["c"]; out["AllExact"];            *)
(*                                                                      *)
(* C(k) refers only to internal stages 3,...,6, since the nonzero       *)
(* explicit second stage cannot satisfy its usual stage-2 identity.    *)
(* "False" means the assumption is NOT imposed; it need not fail.       *)
(* For C2=False,D1=False, the supported Radau chart is implemented.   *)
(* -------------------------------------------------------------------- *)


(* ==================================================================== *)
(* Exact rank-safe inverse reconstruction from auxiliary data.        *)
(* These data are NOT expected as the primary user interface.          *)
(* The node-based charts above and below call this certified engine.    *)
(* In particular, M need not have full rank.                            *)
(* ==================================================================== *)

Clear[RK5SixRankSafeReconstruct,RK5SixRadauNoBoth,
  RK5SixRadauExamples,RK5SixAllExamples];

RK5SixRankSafeReconstruct[data_Association] := Module[
 {c,b,v,w,base,failed,conditionTests,p,s,q,r,t,W4,W5,G4,G5,
  V3,V4,S3,S4,M,rhs,ra,rb,red,part,pivots,ker,
  kparams,h,A,order,c2res,c3res,d1res,checks,allFailures},
 If[!And@@(KeyExistsQ[data,#]& /@ {"c","b","v","w"}),
  Return[Failure["MissingAuxiliaryData",<|
    "Required"->{"c","b","v","w"}|>]]];
 {c,b,v,w}=Lookup[data,{"c","b","v","w"}];
 If[!And@@(ListQ[#]&&Length[#]===6& /@ {c,b,v,w}),
  Return[Failure["DataDimension",<|
   "Message"->"c,b,v,w must each have six components."|>]]];
 If[!TrueQ[And@@(RK5SixExactInputQ /@ Flatten[{c,b,v,w}])],
  Return[Failure["InexactAuxiliaryData",<|
   "Message"->"Use exact real numeric inputs (no floating-point or symbolic variables)."|>]]];
 conditionTests=<|
  "C1Zero"->RK5SixZeroQ[c[[1]]],
  "C2Nonzero"->!RK5SixZeroQ[c[[2]]],
  "B6Nonzero"->!RK5SixZeroQ[b[[6]]],
  "V1Zero"->RK5SixZeroQ[v[[1]]],
  "V2Boundary"->RK5SixZeroQ[v[[2]]+c[[2]]^2/2],
  "W6Boundary"->RK5SixZeroQ[w[[6]]-b[[6]](c[[6]]-1)],
  "Quadrature"->And@@Table[
   RK5SixZeroQ[b.If[k==0,ConstantArray[1,6],c^k]-1/(k+1)],
    {k,0,4}],
  "VMoments"->And@@Table[
   RK5SixZeroQ[b.(v If[k==0,ConstantArray[1,6],c^k])],
    {k,0,2}],
  "VSquared"->RK5SixZeroQ[b.(v^2)],
  "WMoments"->And@@Table[
   RK5SixZeroQ[w.If[k==0,ConstantArray[1,6],c^k]],
    {k,0,3}],
  "WVMoments"->And@@Table[
   RK5SixZeroQ[w.(v If[k==0,ConstantArray[1,6],c^k])],
    {k,0,1}]
 |>;
 failed=Keys[Select[conditionTests,!TrueQ[#]&]];
 If[failed=!={},Return[Failure["AuxiliaryConditions",<|
  "FailedTests"->failed,"Tests"->conditionTests|>]]];
 {p,s,q,r,t}=c[[2;;6]];
 W4=w[[4]]+b[[4]](1-t);W5=w[[5]]+b[[5]](1-t);
 G4=b[[4]](q-t);G5=b[[5]](r-t);
 V3=v[[3]]+p s/2;V4=v[[4]]+p q/2;
 S3=s(s-p);S4=q(q-p);
 M={{W4 V3,W5 V3,W5 V4},{G4 V3,G5 V3,G5 V4},
    {W4 S3,W5 S3,W5 S4},{G4 S3,G5 S3,G5 S4}};
 rhs={p(1-t)/12,p(3-4t)/48,(1-t)(1-2p)/12,
     (8-15p-10t(1-2p))/120};
 ra=MatrixRank[M,ZeroTest->RK5SixZeroQ];
 rb=MatrixRank[Join[M,Transpose[{rhs}],2],ZeroTest->RK5SixZeroQ];
 If[ra!=rb,Return[Failure["IncompatibleRank",<|
   "RankM"->ra,"RankAugmented"->rb,
   "c"->c,"b"->b,"v"->v,"w"->w|>]]];
 red=RowReduce[Join[M,Transpose[{rhs}],2],ZeroTest->RK5SixZeroQ];
 (* Search ONLY among coefficient columns 1,2,3.  FirstPosition
    with its default Heads->True can return 0 (the List head), and
    part[[0]]=... would corrupt the coefficient vector. *)
 pivots=Table[
   SelectFirst[Range[3],!RK5SixZeroQ[red[[j,#]]]&,
     Missing["NoPivot"]],{j,1,ra}];
 If[!VectorQ[pivots,(IntegerQ[#]&&1<=#<=3)&] ||
    !DuplicateFreeQ[pivots],
   Return[Failure["InvalidPivotColumns",<|
     "Pivots"->pivots,"RankM"->ra,"ReducedMatrix"->red|>]]];
 part=ConstantArray[0,3];
 Do[part[[pivots[[j]]]]=red[[j,4]],{j,1,ra}];
 If[Head[part]=!=List || Length[part]=!=3,
   Return[Failure["InvalidParticularVector",<|
     "ParticularCoordinates"->part,"Pivots"->pivots|>]]];
 ker=NullSpace[M,ZeroTest->RK5SixZeroQ];
 kparams=Lookup[data,"KernelParameters",
   ConstantArray[0,Length[ker]]];
 If[!ListQ[kparams]||Length[kparams]!=Length[ker]||
     !TrueQ[And@@(RK5SixExactInputQ /@ kparams)],
  Return[Failure["KernelParameters",<|
   "ExpectedLength"->Length[ker],
   "Message"->"Supply one exact coefficient for each nullspace vector."|>]]];
 h=Map[Together,Fold[Plus,part,
    MapThread[Times,{kparams,ker}]]];
 If[Head[h]=!=List || Length[h]=!=3 ||
    !TrueQ[And@@(RK5SixZeroQ/@(M.h-rhs))],
   Return[Failure["InvalidReconstructionVector",<|
     "Coordinates"->h,"Pivots"->pivots,
     "RankM"->ra,"ReducedMatrix"->red|>]]];
 A=RK5SixRebuildA[c,b,v,w,h];
 order=Together/@RK5SixOrderResiduals[A,b,c];
 c2res=Together[(A.c-c^2/2)[[3;;6]]];
 c3res=Together[(A.(c^2)-c^3/3)[[3;;6]]];
 d1res=Together[b.A+b(c-1)];
 checks=<|
  "Auxiliary"->And@@Values[conditionTests],
  "LinearSystem"->And@@(RK5SixZeroQ/@(M.h-rhs)),
  "RowSums"->And@@(RK5SixZeroQ/@
     (A.ConstantArray[1,6]-c)),
  "ReconstructionV"->And@@(RK5SixZeroQ/@
     (A.c-c^2/2-v)),
  "ReconstructionW"->And@@(RK5SixZeroQ/@
     (b.A+b(c-1)-w)),
  "OrderFive17"->And@@(RK5SixZeroQ/@order)
 |>;
 allFailures=Keys[Select[checks,!TrueQ[#]&]];
 <|
  "AllExact"->(allFailures=={}),"FailedTests"->allFailures,
  "Tests"->checks,"AuxiliaryTests"->conditionTests,
  "A"->A,"b"->b,"c"->c,"v"->v,"w"->w,
  "RankM"->ra,"RankAugmented"->rb,"Nullity"->Length[ker],
  "KernelBasis"->ker,"ParticularCoordinates"->part,
  "KernelParameters"->kparams,"ReconstructionCoordinates"->h,
  "SeventeenResiduals"->order,
  "ActualSimplifyingAssumptions"-><|
   "C2"->And@@(RK5SixZeroQ/@c2res),
   "C3"->And@@(RK5SixZeroQ/@c3res),
   "D1"->And@@(RK5SixZeroQ/@d1res)|>,
  "C2Residuals"->c2res,"C3Residuals"->c3res,
  "D1Residuals"->d1res
 |>
];

(* Two continuous free parameters p=c2 and s=c3, plus an orientation   *)
(* sign.  C(2) and D(1) are genuinely false for generic p,s.         *)
(* Radau quadrature nodes: x=(6-sign Sqrt[6])/10,                     *)
(* y=(6+sign Sqrt[6])/10.  Here c4=x, c5=c6=y, b2=b3=b5=0.         *)
(* Singular node collisions between zero-weight and weighted stages   *)
(* need not be excluded; rank, rather than the Vandermonde, decides.   *)
RK5SixRadauNoBoth[input_Association] := Module[
 {flags,pars,required,missing,extra,orientation,sigma,p,s,x,y,xi,
  bx,by,v3,c,b,v,w,rec,actual,closed,certificate},
 If[KeyExistsQ[input,"RadauStratum"],
  Return[RK5SixRadauExceptional[input]]];
 flags=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 required={"c2","c3"};
 missing=Complement[required,Keys[pars]];
 If[missing=!={},Return[Failure["MissingParameters",<|
  "Chart"->"RadauNoC2NoD1","Required"->required,
  "Missing"->missing|>]]];
 extra=Complement[Keys[pars],required];
 If[extra=!={},Return[Failure["UnexpectedParameters",<|
  "Required"->required,"Unexpected"->extra|>]]];
 If[!TrueQ[And@@(RK5SixExactInputQ/@Lookup[pars,required])],
  Return[Failure["ExactRealParameters",<|
   "Message"->"Provide two exact real numbers."|>]]];
 orientation=Lookup[input,"Orientation",1];
 If[!MemberQ[{1,-1},orientation],
  Return[Failure["Orientation",<|
    "Message"->"Orientation must be +1 or -1."|>]]];
 p=pars["c2"];s=pars["c3"];
 sigma=orientation Sqrt[6];
 x=(6-sigma)/10;y=(6+sigma)/10;
 xi=2/5-sigma/15;
 If[Or@@(RK5SixZeroQ/@{p,s,p-s,p-xi}),
  Return[Failure["RadauChartSingular",<|
   "Message"->"Require c2!=0, c3!=0, c2!=c3 and c2!=xi. The excluded locus is not classified by this chart.",
   "xi"->xi,"FreeParameters"->pars|>]]];
 bx=(16+sigma)/36;by=(16-sigma)/36;
 v3=Together[-p s(s-xi)/(2(p-xi))];
 c={0,p,s,x,y,y};
 b={1/9,0,0,bx,0,by};
 v={0,-p^2/2,v3,0,0,0};
 w={0,0,0,0,by(1-y),by(y-1)};
 rec=RK5SixRankSafeReconstruct[<|
   "c"->c,"b"->b,"v"->v,"w"->w|>];
 If[FailureQ[rec],Return[rec]];
 closed=Together/@{
  (-21+6 sigma)(p-xi)/(100 s(s-p)),
  (123+78 sigma)(p-xi)/(500 s(s-p)),
  (168+73 sigma)/125
 };
 certificate=And@@(RK5SixZeroQ/@
   (rec["ReconstructionCoordinates"]-closed));
 If[!TrueQ[certificate],
  Return[Failure["ClosedFormCertificate",<|
   "Chart"->"RadauNoC2NoD1",
   "Computed"->rec["ReconstructionCoordinates"],
   "Expected"->closed|>]]];
 actual=rec["ActualSimplifyingAssumptions"];
 Join[rec,<|
   "ClosedFormCoordinates"->closed,
   "ClosedFormCertificate"->certificate,
   "Chart"->"RadauNoC2NoD1",
   "NumberOfFreeParameters"->2,
   "ParameterNames"->required,"FreeParameters"->pars,
   "Assumptions"->flags,"Orientation"->orientation,
   "xi"->xi,"RadauNodes"->{x,y},
   "ActualSimplifyingAssumptions"->actual|>]
];

(* Regression: two orientations and a repeated-node stage case,      *)
(* plus the rank-two endpoint Butcher 236a auxiliary system.         *)
RK5SixRadauExamples[] := Module[
 {flags,p1,p2,collision,k0,kr,checks},
 flags=<|"C2"->False,"C3"->False,"D1"->False,
         "C6EqualsOne"->False|>;
 p1=RK5SixConstruct[<|"Assumptions"->flags,
  "FreeParameters"-><|"c2"->1/3,"c3"->1/2|>|>];
 p2=RK5SixConstruct[<|"Assumptions"->flags,
  "Orientation"->-1,
  "FreeParameters"-><|"c2"->1/4,"c3"->2/3|>|>];
 collision=RK5SixConstruct[<|"Assumptions"->flags,
  "FreeParameters"-><|"c2"->1/3,
   "c3"->(6-Sqrt[6])/10|>|>];
 k0=RK5SixExample[]["Butcher236a"];
 kr=If[AssociationQ[k0],RK5SixRankSafeReconstruct[<|
   "c"->k0["c"],"b"->k0["b"],
   "v"->k0["v"],"w"->k0["w"]|>],$Failed];
 checks=<|
  "OrientationPlus"->AssociationQ[p1]&&TrueQ[p1["AllExact"]]&&
    TrueQ[p1["ClosedFormCertificate"]],
  "OrientationMinus"->AssociationQ[p2]&&TrueQ[p2["AllExact"]]&&
    TrueQ[p2["ClosedFormCertificate"]],
  "CoincidentNodes"->AssociationQ[collision]&&
    TrueQ[collision["AllExact"]]&&
    TrueQ[collision["ClosedFormCertificate"]]&&
    RK5SixZeroQ[collision["c"][[3]]-collision["c"][[4]]],
  "GenuinelyWithoutC2"->AssociationQ[p1]&&
    !TrueQ[p1["ActualSimplifyingAssumptions"]["C2"]],
  "GenuinelyWithoutD1"->AssociationQ[p1]&&
    !TrueQ[p1["ActualSimplifyingAssumptions"]["D1"]],
  "Butcher236aRankTwo"->AssociationQ[kr]&&
    TrueQ[kr["AllExact"]]&&kr["RankM"]===2&&
    kr["Nullity"]===1
 |>;
 <|"AllExact"->And@@Values[checks],"Tests"->checks,
   "FailedTests"->Keys[Select[checks,!TrueQ[#]&]],
   "RadauPlus"->p1,"RadauMinus"->p2,
   "Collision"->collision,"Butcher236aRankSafe"->kr|>
];

(* EXAMPLE
 Get["RK5SixStageConstructor.wl"];
 audit=RK5SixAllExamples[];
 {audit["AllExact"],audit["FailedTests"]}   (* {True,{}} *)

 res=RK5SixConstruct[<|
  "Assumptions"-><|"C2"->False,"C3"->False,
    "D1"->False,"C6EqualsOne"->False|>,
  "FreeParameters"-><|"c2"->1/3,"c3"->1/2|>|>];
 {res["AllExact"],res["NumberOfFreeParameters"],res["RankM"],
  res["ActualSimplifyingAssumptions"]}
 res["A"]//MatrixForm;res["b"];res["c"];

 (* Repeat with "Orientation" -> -1 to exchange the Radau nodes. *)
 (* Invalid singular parameters return Failure, not bogus tableaux. *)
*)


(* ===================================================================== *)
(* Exceptional Radau limits of the C2=False, D1=False chart.            *)
(*                                                                    *)
(* RadauStratum="C3Zero" or "C3EqualsC2" fixes                       *)
(* c2=xi=(2/5-sigma/15) and c3=0 or c3=xi, respectively.               *)
(* The only independent free input is v3. All 17 conditions are exact.  *)
(* The excluded value v3=-(c2*c3)/2 is genuinely impossible on this     *)
(* support: it makes the rank compatibility condition fail.            *)
(* ===================================================================== *)

Clear[RK5SixRadauExceptional,RK5SixRadauExceptionalExamples];
RK5SixRadauExceptional[input_Association] := Module[
 {flags,pars,stratum,orientation,sigma,x,y,xi,p,s,z,
  bx,by,c,b,v,w,V3,closed,rec,certificate,missing,extra},
 flags=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 stratum=Lookup[input,"RadauStratum",Missing["RadauStratum"]];
 orientation=Lookup[input,"Orientation",1];
 If[!MemberQ[{"C3Zero","C3EqualsC2"},stratum],
  Return[Failure["RadauStratum",<|
   "Message"->"Select RadauStratum C3Zero or C3EqualsC2."|>]]];
 If[!MemberQ[{1,-1},orientation],
  Return[Failure["Orientation",<|
   "Message"->"Orientation must be +1 or -1."|>]]];
 If[!AssociationQ[pars],
  Return[Failure["FreeParameters",<|
   "Message"->"FreeParameters must be an Association."|>]]];
 missing=Complement[{"v3"},Keys[pars]];
 extra=Complement[Keys[pars],{"v3"}];
 If[missing=!={}||extra=!={},
  Return[Failure["Parameters",<|
   "Required"->{"v3"},"Missing"->missing,"Unexpected"->extra|>]]];
 z=pars["v3"];
 If[!RK5SixExactInputQ[z],
  Return[Failure["ExactRealParameters",<|
   "Message"->"Supply one exact real value of v3."|>]]];
 sigma=orientation Sqrt[6];
 x=(6-sigma)/10;
 y=(6+sigma)/10;
 xi=2/5-sigma/15;
 p=xi;
 s=If[stratum==="C3Zero",0,xi];
 bx=(16+sigma)/36;
 by=(16-sigma)/36;
 V3=Together[z+p s/2];
 If[RK5SixZeroQ[V3],
  Return[Failure["RadauIncompatible",<|
    "Message"->"v3 + c2*c3/2 must be nonzero.",
    "ForbiddenValue"->-p s/2,"RadauStratum"->stratum|>]]];
 c={0,p,s,x,y,y};
 b={1/9,0,0,bx,0,by};
 v={0,-p^2/2,z,0,0,0};
 w={0,0,0,0,by(1-y),by(y-1)};
 rec=RK5SixRankSafeReconstruct[<|
    "c"->c,"b"->b,"v"->v,"w"->w|>];
 If[FailureQ[rec],Return[rec]];
 closed=Together/@{
   (54-19 sigma)/(1000 V3),
   (-18-23 sigma)/(1000 V3),
   (168+73 sigma)/125
 };
 certificate=And@@(RK5SixZeroQ/@
    (rec["ReconstructionCoordinates"]-closed));
 If[!TrueQ[certificate],
  Return[Failure["ClosedFormCertificate",<|
    "Computed"->rec["ReconstructionCoordinates"],
    "Expected"->closed|>]]];
 Join[rec,<|
   "Chart"->"RadauExceptional",
   "RadauStratum"->stratum,
   "Orientation"->orientation,
   "NumberOfFreeParameters"->1,
   "ParameterNames"->{"v3"},
   "FreeParameters"->pars,
   "Assumptions"->flags,
   "xi"->xi,
   "RadauNodes"->{x,y},
   "ClosedFormCoordinates"->closed,
   "ClosedFormCertificate"->certificate|>]
];

RK5SixRadauExceptionalExamples[] := Module[{flags,cases,outputs,checks},
 flags=<|"C2"->False,"C3"->False,
          "D1"->False,"C6EqualsOne"->False|>;
 cases={{"C3Zero",1},{"C3Zero",-1},
        {"C3EqualsC2",1},{"C3EqualsC2",-1}};
 outputs=Table[
  RK5SixConstruct[<|"Assumptions"->flags,
    "RadauStratum"->item[[1]],"Orientation"->item[[2]],
    "FreeParameters"-><|"v3"->1/7|>|>],
  {item,cases}];
 checks=Table[
  AssociationQ[outputs[[j]]]&&
    TrueQ[outputs[[j]]["AllExact"]]&&
    TrueQ[outputs[[j]]["ClosedFormCertificate"]]&&
    outputs[[j]]["RankM"]===3&&
    !TrueQ[outputs[[j]]["ActualSimplifyingAssumptions"]["D1"]],
  {j,Length[cases]}];
 <|"AllExact"->And@@checks,
   "Tests"->AssociationThread[cases->checks],
   "FailedTests"->Pick[cases,Not/@checks],
   "Examples"->outputs|>
];

Clear[RK5SixAllExamples];
RK5SixAllExamples[] := Module[
 {old,new,exceptional,jac,witnessCases,witnesses,audit,
  orientations,counts,target,checks,branchI,hist,table,jacI,endp},
 old=RK5SixExtendedExamples[];
 new=RK5SixRadauExamples[];
 exceptional=RK5SixRadauExceptionalExamples[];
 jac=RK5SixJacobianRankAtButcher236a[];
 witnessCases=Flatten[Table[
   With[{x=(6-sgn Sqrt[6])/10,y=(6+sgn Sqrt[6])/10},
    {{0,x,x,y,x,y},{0,y,x,y,x,y},
     {0,x,y,x,x,y},{0,y,y,x,x,y}}],
   {sgn,{1,-1}}],1];
 witnesses=RK5SixRadauAdditionalWitness/@witnessCases;
 audit=RK5SixRadauFullAudit[];
 branchI=RK5SixBranchIWitness[];
 hist=RK5SixHistoricalExamples[];
 table=RK5SixTableRepresentatives[];
 jacI=RK5SixJacobianRankAtBranchI[];
 endp=RK5SixEndpointIdentities[];
 orientations={"Plus","Minus"};
 target={38,16,0};
 counts=Table[
   If[AssociationQ[audit[side]],
    Lookup[audit[side]["Counts"],
      {"CertifiedExcluded","CertifiedRealizable","Unresolved"},0],
    Missing["AuditFailed"]],{side,orientations}];
 checks=<|
  "ExtendedChartRegression"->AssociationQ[old]&&TrueQ[old["AllExact"]],
  "RadauChartRegression"->AssociationQ[new]&&TrueQ[new["AllExact"]],
  "RadauExceptionalRegression"->AssociationQ[exceptional]&&TrueQ[exceptional["AllExact"]],
  "Butcher236aJacobianRank15"->AssociationQ[jac]&&
    TrueQ[jac["OrderFiveExact"]]&&TrueQ[jac["Rank15"]]&&
    jac["Dimensions"]==={17,21},
  "EightAdditionalRadauWitnesses"->And@@(
    (AssociationQ[#]&&TrueQ[#["AllExact"]]&&
     TrueQ[#["ClosedFormCertificate"]])&/@witnesses),
  "Radau54CountsBothOrientations"->And@@(SameQ[#,target]&/@counts),
  "BranchIWitness"->AssociationQ[branchI]&&TrueQ[branchI["AllExact"]]&&
    TrueQ[And@@Values[branchI["BranchIConditions"]]],
  "HistoricalExamples"->AssociationQ[hist]&&TrueQ[hist["AllExact"]],
  "TableRepresentatives"->AssociationQ[table]&&TrueQ[table["AllExact"]],
  "BranchIJacobianRank17"->AssociationQ[jacI]&&TrueQ[jacI["Rank17"]]&&
    TrueQ[jacI["OrderFiveExact"]],
  "EndpointIdentities"->AssociationQ[endp]&&TrueQ[endp["AllExact"]],
  "FiveStageCounterexample"->TrueQ[RK5SixFiveStageCounterexample[]["Certified"]],
  "RevisionChecks"->TrueQ[RK5SixRevisionChecks[]["AllExact"]]
 |>;
 <|"AllExact"->And@@Values[checks],
  "FailedTests"->Keys[Select[checks,!TrueQ[#]&]],
  "Tests"->checks,
  "Old"->old,"New"->new,"Exceptional"->exceptional,
  "Butcher236aJacobian"->jac,"RadauAdditionalWitnesses"->witnesses,
  "RadauAuditCounts"->AssociationThread[orientations->counts],
  "BranchI"->branchI,"Historical"->hist,
  "TableRepresentatives"->table,"BranchIJacobian"->jacI|>
];

(* Examples:                                                             *)
(* Get["RK5SixStageConstructor.wl"];                                 *)
(* RK5SixAllExamples[]["AllExact"]                                       *)
(* out=RK5SixConstruct[<|                                                *)
(*  "Assumptions"-><|"C2"->False,"C3"->False,                           *)
(*   "D1"->False,"C6EqualsOne"->False|>,                                  *)
(*  "RadauStratum"->"C3Zero", "Orientation"->1,                          *)
(*  "FreeParameters"-><|"v3"->1/7|>|>];                                  *)
(* {out["AllExact"],out["RankM"],out["ClosedFormCertificate"]}            *)

(* ===================================================================== *)
(* Exact symbolic Jacobian check at the classical Butcher RK(6,5) 236a tableau. *)
(* ===================================================================== *)
RK5SixJacobianRankAtButcher236a[] := Module[
 {aa,bb,positions,amat,cc,eq,variables,reference,kA,kb,
  values,jac,jac0,res},
 aa=Table[Unique["aa"],{15}];
 bb=Table[Unique["bb"],{6}];
 positions=Flatten[Table[{i,j},{i,2,6},{j,1,i-1}],1];
 amat=ConstantArray[0,{6,6}];
 Do[amat[[Sequence@@positions[[k]]]]=aa[[k]],{k,15}];
 cc=amat.ConstantArray[1,6];
 eq=RK5SixOrderResiduals[amat,bb,cc];
 variables=Join[aa,bb];
 reference=RK5SixExample[]["Butcher236a"];
 If[!AssociationQ[reference]||!TrueQ[reference["AllExact"]],
  Return[Failure["Butcher236aReference",<||>]]];
 kA=reference["A"];kb=reference["b"];
 values=Join[(Extract[kA,#]& /@ positions),kb];
 jac=Table[D[eq[[i]],variables[[j]]],{i,17},{j,21}];
 jac0=jac /. Thread[variables->values];
 res=Together/@(eq/.Thread[variables->values]);
 <|"Rank"->MatrixRank[jac0,ZeroTest->RK5SixZeroQ],
   "ExpectedRank"->15,
   "OrderFiveExact"->And@@(RK5SixZeroQ/@res),
   "Rank15"->(MatrixRank[jac0,ZeroTest->RK5SixZeroQ]===15),
   "Dimensions"->Dimensions[jac0]|>
];


(* ===================================================================== *)
(* Exact Radau node-word audit: 38 excluded, 16 constructed, 0 unknown.  *)
(* Each of 54 words per orientation has 3 independent grouped-weight    *)
(* parameters and 10 independent strictly-lower-triangular A entries.  *)
(* The 17 conditions are tested in their original polynomial form.     *)
(* CertifiedRealizable requires a direct, exactly verified tableau.    *)
(* CertifiedExcluded requires a mathematical obstruction or            *)
(* Resolve[Exists[...],Reals] === False. Others are Unresolved.          *)
(* No expected count is used to assign a status.                        *)
(* ===================================================================== *)

(* Two new Radau templates, each valid for c2=x or c2=y in both
   algebraic orientations. They supply four additional word certificates.
   Values come from an exact solution of X H Y^T=R and are checked again
   through the rank-safe constructor and all 17 original residuals. *)
Clear[RK5SixRadauAdditionalWitness];
RK5SixRadauAdditionalWitness[c_List] := Module[
 {sig,x,y,Bx,By,p,b,v,w,lambda,kind,rec,expected},
 If[Length[c]!=6 || !And@@(RK5SixExactInputQ/@c),
  Return[Failure["ExactNodes",<||>]]];
 y=c[[6]];sig=10 y-6;x=(6-sig)/10;
 If[!RK5SixZeroQ[sig^2-6]||!RK5SixZeroQ[c[[1]]]||
   !Or@@(RK5SixZeroQ[c[[2]]-#]&/@{x,y}),
  Return[Failure["UnsupportedRadauWord",<||>]]];
 p=c[[2]];Bx=(16+sig)/36;By=(16-sig)/36;
 kind=Which[
  RK5SixZeroQ[c[[3]]-x]&&RK5SixZeroQ[c[[4]]-y]&&
    RK5SixZeroQ[c[[5]]-x],"A",
  RK5SixZeroQ[c[[3]]-y]&&RK5SixZeroQ[c[[4]]-x]&&
    RK5SixZeroQ[c[[5]]-x],"B",
  True,"Unsupported"];
 If[kind==="Unsupported",Return[Failure["UnsupportedRadauWord",<||>]]];
 v={0,-p^2/2,0,0,0,0};
 If[kind==="A",
  b={1/9,0,Bx/2,0,Bx/2,By};
  lambda=(41+26 sig)/360;
  w={0,0,lambda,By(1-y),-lambda,By(y-1)};
  expected={(168+73 sig)/125,2/5+sig/60,
    14/25-73 sig/300};,
  b={1/9,0,0,Bx/2,Bx/2,By};
  lambda=-(41+26 sig)/1368;
  w={0,0,By(1-y),lambda,-lambda,By(y-1)};
  expected={(168-73 sig)/125,-98/125+511 sig/1500,
    2/5+sig/60};
 ];
 rec=RK5SixRankSafeReconstruct[<|
  "c"->c,"b"->b,"v"->v,"w"->w|>];
 If[!AssociationQ[rec]||!TrueQ[rec["AllExact"]],
  Return[Failure["ReconstructionFailed",<|
   "WordType"->kind,"Result"->rec|>]]];
 If[!And@@(RK5SixZeroQ/@
    (rec["ReconstructionCoordinates"]-expected)),
  Return[Failure["ClosedCoefficientMismatch",<|
   "WordType"->kind,"Coordinates"->rec["ReconstructionCoordinates"]|>]]];
 Join[rec,<|"Chart"->"RadauAdditionalExact",
   "WordType"->kind,"ClosedFormCertificate"->True|>]
];

Options[RK5SixRadauCertifyWord]={
 "SearchUnresolved"->False,"FindSeconds"->20,"ResolveSeconds"->120,
 "GroebnerCheck"->False};
Options[RK5SixRadauWordAudit]=Options[RK5SixRadauCertifyWord];
Options[RK5SixRadauFullAudit]=Options[RK5SixRadauCertifyWord];

RK5SixRadauWords[orientation_:1] := Module[{sigma,x,y},
 If[!MemberQ[{1,-1},orientation],Return[$Failed]];
 sigma=orientation Sqrt[6];x=(6-sigma)/10;y=(6+sigma)/10;
 (Join[{0},#,{y}]& /@
  Tuples[{{x,y},{0,x,y},{0,x,y},{0,x,y}}])
];

RK5SixRadauCertifyWord[c_List,OptionsPattern[]] := Module[
 {sigma,x,y,g0,gx,gy,groups,pivots,free,aa,be,amat,bb,
  positions,eq,variables,conds,sol,sub,an,bn,res,findT,resolveT,
  statement,decision,good,groupsum,wit,orient,
  radLetter,radWord,radReason,radGrb},
 If[Length[c]!=6 || !And@@(RK5SixExactInputQ/@c),
  Return[Failure["RadauInput",<|"Message"->"Six exact real abscissae required."|>]]];
 If[!RK5SixZeroQ[c[[1]]]||RK5SixZeroQ[c[[2]]],
  Return[Failure["RadauBoundary",<||>]]];
 y=c[[6]];x=Together[6/5-y];
 If[!RK5SixZeroQ[10y^2-12y+3]||
   !RK5SixZeroQ[x+y-6/5]||
   !And@@(Function[z,Or@@(RK5SixZeroQ[z-#]&/@{0,x,y})]/@c),
  Return[Failure["NotRadauSupport",<|"Nodes"->c|>]]];
 g0=Select[Range[6],RK5SixZeroQ[c[[#]]]&];
 gx=Select[Range[6],RK5SixZeroQ[c[[#]]-x]&];
 gy=Select[Range[6],RK5SixZeroQ[c[[#]]-y]&];
 groups={g0,gx,gy};
 (* w^T c^k=0, k=0,1,2, forces the grouped w sum at y to zero;
    but w6=b6(y-1)!=0, so y must appear before stage six. *)
 If[gx==={},
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
    "Certificate"->"MissingX: the positive Radau grouped quadrature weight Bx cannot be represented."|>]];
 If[gy==={6},
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
    "Certificate"->"UniqueEndpointY: grouped adjoint moments imply w6=0, but w6=b6(y-1)!=0."|>]];
 (* If c2=x and no later stage has node x, the x grouped moment
    forces b2*v2=0, contradicting b2=Bx!=0 and v2=-x^2/2!=0. *)
 If[RK5SixZeroQ[c[[2]]-x] && gx==={2},
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
    "Certificate"->"UniqueStage2X: b2=Bx!=0 and v2=-x^2/2!=0 contradict the grouped b*v moment."|>]];
 (* New independent no-division obstruction from the third row of M h=r.
    If sigma3=c3(c3-c2)=0 and sigma4=c4(c4-c2)=0, the left side
    is identically zero whereas r3=(1-c6)(1-2 c2)/12 != 0 for
    either Radau node c2 and the endpoint c6=y. This eliminates
    seven further words per orientation after the three prefilters. *)
 If[(RK5SixZeroQ[c[[3]]]||RK5SixZeroQ[c[[3]]-c[[2]]]) &&
    (RK5SixZeroQ[c[[4]]]||RK5SixZeroQ[c[[4]]-c[[2]]]),
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
    "Certificate"->"ZeroSigma34: sigma3=sigma4=0 but r3=(1-c6)(1-2*c2)/12 != 0.",
    "NonzeroR3"->Together[(1-c[[6]])(1-2 c[[2]])/12]|>]];
 (* Additional closed-form tableaux verified by rank-safe reconstruction. *)
 wit=RK5SixRadauAdditionalWitness[c];
 If[AssociationQ[wit] && TrueQ[wit["AllExact"]] &&
   TrueQ[wit["ClosedFormCertificate"]],
  Return[<|"Nodes"->c,"Status"->"CertifiedRealizable",
   "Certificate"->"Additional closed-form Radau tableau, checked exactly against all 17 conditions.",
   "A"->wit["A"],"b"->wit["b"],"c"->c,
   "SeventeenResiduals"->wit["SeventeenResiduals"]|>]];
 (* Four independently verified exact Radau examples (two word types,
    each in both orientations). These witnesses precede any heavy search. *)
 If[RK5SixZeroQ[c[[4]]-x] && RK5SixZeroQ[c[[5]]-y] &&
   ((RK5SixZeroQ[c[[2]]-x]&&RK5SixZeroQ[c[[3]]-y])||
    (RK5SixZeroQ[c[[2]]-y]&&RK5SixZeroQ[c[[3]]-x])),
  orient=If[RK5SixZeroQ[y-(6+Sqrt[6])/10],1,-1];
  wit=RK5SixConstruct[<|
    "Assumptions"-><|"C2"->False,"C3"->False,
      "D1"->False,"C6EqualsOne"->False|>,
    "Orientation"->orient,
    "FreeParameters"-><|"c2"->c[[2]],"c3"->c[[3]]|>|>];
  If[AssociationQ[wit] && TrueQ[wit["AllExact"]] &&
    And@@(RK5SixZeroQ/@(wit["c"]-c)),
   Return[<|"Nodes"->c,"Status"->"CertifiedRealizable",
     "Certificate"->"Closed Radau tableau, verified by the 17 exact order conditions.",
     "A"->wit["A"],"b"->wit["b"],"c"->c,
     "SeventeenResiduals"->wit["SeventeenResiduals"]|>]]
 ];
 (* Ten further word types have exact Q(Sqrt[6]) tableaux. *)
 wit=RK5SixRadauExtraWitness[c];
 If[AssociationQ[wit] && TrueQ[wit["AllExact"]],
  Return[<|"Nodes"->c,"Status"->"CertifiedRealizable",
   "Certificate"->"Exact Radau tableau (rank-safe reconstruction), checked against all 17 conditions.",
   "A"->wit["A"],"b"->wit["b"],"c"->c,
   "SeventeenResiduals"->wit["SeventeenResiduals"]|>]];
 (* Analytic exclusions of the eight further words (theorem "Exclusion of
    eight further Radau words" in the paper, parts (a)-(d)). The word is
    the letter string of c2..c5 over {0,x,y}. Groebner bases are used only
    when "GroebnerCheck" -> True, as an independent check. *)
 radLetter=Function[z,Which[RK5SixZeroQ[z],"0",RK5SixZeroQ[z-x],"x",True,"y"]];
  radWord=StringJoin[radLetter/@c[[2;;5]]];
  radReason=Which[
   MemberQ[{"xxyy","yxyy"},radWord],
    "(a) c4=c5=c6, so gamma4=gamma5=0 and Delta_W=0, impossible for c6!=1.",
   MemberQ[{"y0xy","yyxy"},radWord],
    "(b) sigma3=0 and gamma5=0, so row 4 of M vanishes while r4=(20y^2-25y+8)/120!=0.",
   radWord==="yx0y",
    "(c) c4=0 alone at node 0: Delta_V!=0 gives v4!=0, Z_0=b4 v4=0 gives b4=0, so gamma4=gamma5=0 and Delta_W=0.",
   MemberQ[{"y0x0","yx00","yxxx"},radWord],
    "(d) stages 2 and 6 alone at y: the grouped w-moments give v6=v2, so Z_y=B_y v2=-B_y y^2/2!=0.",
   True,None];
  If[radReason=!=None,
   radGrb=If[TrueQ[OptionValue["GroebnerCheck"]],
     <|"GroebnerCheck"->TrueQ[RK5SixRadauGroebnerExclusion[c]]|>,<||>];
   Return[Join[<|"Nodes"->c,"Status"->"CertifiedExcluded",
     "Certificate"->"Analytic: "<>radReason,"Word"->radWord|>,radGrb]]];
 (* Optional Groebner obstruction (independent check only). *)
 If[TrueQ[OptionValue["GroebnerCheck"]] &&
   TrueQ[RK5SixRadauGroebnerExclusion[c]],
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
   "Certificate"->"GroebnerBasis of the reduced polynomial system (with s^2=6 symbolic and z*b6=1) is {1}."|>]];
 (* By default this is a fast, fully reproducible certified census.
    Optional quantified search can be expensive. *)
 If[!TrueQ[OptionValue["SearchUnresolved"]],
  Return[<|"Nodes"->c,"Status"->"Unresolved",
    "Certificate"->"No exact analytical obstruction or verified witness; quantified search not requested."|>]];
 (* Eliminate three grouped weights without divisions. Keep b6 free. *)
 pivots={1,First[gx],First[Complement[gy,{6}]]};
 free=Complement[Range[6],pivots];
 aa=Table[Unique["alpha"],{10}];
 be=Table[Unique["beta"],{3}];
 bb=ConstantArray[0,6];
 Do[bb[[free[[i]]]]=be[[i]],{i,3}];
 groupsum={1/9,(16+(6-10x))/36,(16-(6-10x))/36};
 Do[
  bb[[pivots[[i]]]]=Together[groupsum[[i]]-
     Total[bb[[Complement[groups[[i]],{pivots[[i]]}]]]]],
  {i,3}];
 positions={{3,2},{4,2},{4,3},{5,2},{5,3},{5,4},
            {6,2},{6,3},{6,4},{6,5}};
 amat=ConstantArray[0,{6,6}];
 amat[[2,1]]=c[[2]];
 Do[amat[[Sequence@@positions[[k]]]]=aa[[k]],{k,10}];
 Do[amat[[i,1]]=c[[i]]-Total[amat[[i,2;;i-1]]],{i,3,6}];
 eq=Together/@RK5SixOrderResiduals[amat,bb,c];
 (* Five pure quadrature equations vanish algebraically by construction. *)
 If[!And@@(RK5SixZeroQ/@eq[[{1,2,3,5,9}]]),
  Return[Failure["QuadratureElimination",<|"Nodes"->c|>]]];
 variables=Join[aa,be];
 conds=And@@Thread[eq[[Complement[Range[17],{1,2,3,5,9}]]]==0]&&
      bb[[6]]!=0;
 findT=OptionValue["FindSeconds"];
 resolveT=OptionValue["ResolveSeconds"];
 sol=TimeConstrained[Quiet[Check[
    FindInstance[conds,variables,Reals,1],$Failed]],findT,$Aborted];
 If[ListQ[sol] && Length[sol]>0 && ListQ[sol[[1]]],
  sub=sol[[1]];
  an=amat/.sub; bn=bb/.sub;
  res=Together/@RK5SixOrderResiduals[an,bn,c];
  (* Check row sums componentwise. *)
  good=And@@(RK5SixZeroQ/@res) &&
     And@@(RK5SixZeroQ/@(an.ConstantArray[1,6]-c)) &&
     !RK5SixZeroQ[bn[[6]]];
  If[good,
   Return[<|"Nodes"->c,"Status"->"CertifiedRealizable",
      "Certificate"->"Exact witness verifies all 17 original order conditions.",
      "A"->an,"b"->bn,"c"->c,"SeventeenResiduals"->res|>]]
 ];
 statement=Exists[variables,conds];
 decision=TimeConstrained[Quiet[Check[
    Resolve[statement,Reals],$Failed]],resolveT,$Aborted];
 If[decision===False,
  Return[<|"Nodes"->c,"Status"->"CertifiedExcluded",
    "Certificate"->"Resolve[Exists[all free variables, 17 polynomial equations and b6!=0], Reals] returned False."|>]];
 <|"Nodes"->c,"Status"->"Unresolved",
   "FindResult"->If[sol===$Aborted,"TimedOut","NoExactVerifiedWitness"],
   "ResolveResult"->If[decision===$Aborted,"TimedOut",decision]|>
];

RK5SixRadauWordAudit[orientation_:1,opts:OptionsPattern[]] := Module[
 {words,results,statuses,counts},
 words=RK5SixRadauWords[orientation];
 If[words===$Failed,Return[Failure["Orientation",<||>]]];
 results=RK5SixRadauCertifyWord[#,opts]&/@words;
 statuses=(If[AssociationQ[#],Lookup[#,"Status","Unresolved"],"Unresolved"]& /@ results);
 counts=Counts[statuses];
 <|"Orientation"->orientation,"Total"->Length[words],
   "Counts"->counts,"AllDecided"->FreeQ[statuses,"Unresolved"],
   "Words"->results|>
];
RK5SixRadauFullAudit[opts:OptionsPattern[]] := <|
 "Plus"->RK5SixRadauWordAudit[1,opts],
 "Minus"->RK5SixRadauWordAudit[-1,opts]|>;

(* ======================================================================= *)
(* Parameter-driven published fifth-order cores, displayed as tableaux.     *)
(* This addition does not alter any of the earlier exact constructors.      *)
(* The D(1)-only chart handles b2 != 0 and the two quadratic deviation     *)
(* branches. Its high-precision realization is intended for published       *)
(* decimal coefficient sets such as Tsitouras (2011).                       *)
(* ======================================================================= *)

Clear[RK5SixD1GeneralChart,RK5SixButcherTableau];

RK5SixD1GeneralChart[input_Association] := Module[
 {flags,pars,required={"c2","c3","c4","c5","b2","a43"},
  missing,extra,prec,root,p,s,q,r,z2,h,c,ids,V,weights,b,
  v2,L,base,direction,qa,qb,qc,disc,z3,v,w,
  G4,G5,V3,V4,S3,S4,mat,rhs,coords,a,res,
  deviation,rows,orderBound,err},
 flags=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 If[!AssociationQ[flags]||!AssociationQ[pars],
  Return[Failure["InputType",<||>]]];
 If[!(TrueQ[Lookup[flags,"D1",False]]&&
       TrueQ[Lookup[flags,"C6EqualsOne",False]])||
       TrueQ[Lookup[flags,"C2",False]],
  Return[Failure["D1GeneralAssumptions",<|
    "Required"->"D1=True, C6EqualsOne=True, C2=False"|>]]];
 missing=Complement[required,Keys[pars]];
 extra=Complement[Keys[pars],required];
 If[missing=!={}||extra=!={},
  Return[Failure["D1GeneralParameters",<|
   "Required"->required,"Missing"->missing,"Unexpected"->extra|>]]];
 If[!And@@(RK5SixExactInputQ/@Lookup[pars,required]),
  Return[Failure["ExactRealParameters",<|
   "Message"->"Use exact rational or real algebraic input values."|>]]];
 prec=Lookup[input,"WorkingPrecision",60];
 root=Lookup[input,"Root","Minus"];
 If[!IntegerQ[prec]||prec<35||!MemberQ[{"Plus","Minus"},root],
  Return[Failure["D1GeneralOptions",<|
   "Message"->"WorkingPrecision >= 35 and Root = Plus or Minus are required."|>]]];
 {p,s,q,r,z2,h}=N[Lookup[pars,required],prec];
 c={0,p,s,q,r,1};
 If[Min[Abs[{p,s,q,r,1}]]<10^(-Floor[prec/3])||
    Min[Flatten[Table[Abs[c[[i]]-c[[j]]],{i,1,6},{j,i+1,6}]]]<
      10^(-Floor[prec/3]),
  Return[Failure["CoincidentD1Nodes",<|"Nodes"->c|>]]];
 ids={1,3,4,5,6};
 V=RK5SixMomentRows[c,ids,4];
 weights=LinearSolve[V,
   Table[1/(k+1)-z2 p^k,{k,0,4}]];
 b=ReplacePart[ConstantArray[0,6],Thread[ids->weights]];
 b[[2]]=z2;
 If[Abs[b[[6]]]<10^(-Floor[prec/3]),
  Return[Failure["LastWeightZero",<||>]]];
 v2=-p^2/2;
 L=Table[b[[j]] c[[j]]^k,{k,0,2},{j,4,6}];
 base=LinearSolve[L,
   Table[-z2 v2 p^k,{k,0,2}]];
 direction=LinearSolve[L,
   Table[-b[[3]] s^k,{k,0,2}]];
 qa=b[[3]]+Sum[b[[j]] direction[[j-3]]^2,{j,4,6}];
 qb=2 Sum[b[[j]] base[[j-3]] direction[[j-3]],{j,4,6}];
 qc=z2 v2^2+Sum[b[[j]] base[[j-3]]^2,{j,4,6}];
 disc=qb^2-4 qa qc;
 If[Abs[qa]<10^(-Floor[prec/3])||!TrueQ[disc>0],
  Return[Failure["D1QuadraticBranch",<|
   "LeadingCoefficient"->qa,"Discriminant"->disc|>]]];
 z3=(-qb+If[root==="Plus",1,-1] Sqrt[disc])/(2 qa);
 v=Join[{0,v2,z3},base+z3 direction];
 w=ConstantArray[0,6];
 G4=b[[4]](q-1);G5=b[[5]](r-1);
 V3=v[[3]]+p s/2;V4=v[[4]]+p q/2;
 S3=s(s-p);S4=q(q-p);
 mat={{G5 V3,G5 V4},{G5 S3,G5 S4}};
 rhs={-p/48-G4 V3 h,(5 p-2)/120-G4 S3 h};
 coords=Prepend[LinearSolve[mat,rhs],h];
 a=RK5SixRebuildA[c,b,v,w,coords];
 res=N[RK5SixOrderResiduals[a,b,c],prec-10];
 err=Max[Abs[res]];
 rows=Max[Abs[a.ConstantArray[1,6]-c]];
 deviation=Max[Abs[b.a+b(c-1)]];
 orderBound=10^(-Floor[prec/2]);
 If[!TrueQ[Max[err,rows,deviation]<orderBound],
  Return[Failure["D1NumericalCertification",<|
   "OrderResidualInfinity"->err,"RowResidualInfinity"->rows,
   "D1ResidualInfinity"->deviation|>]]];
 <|"Chart"->"D1General","Assumptions"->flags,
   "FreeParameters"->pars,"Root"->root,
   "NumericallyCertified"->True,
   "ResidualInfinity"->err,
   "A"->a,"b"->b,"c"->c,
   "v"->v,"w"->w|>
];

(* Single user-facing constructor.  All previously existing computational  *)
(* routines remain available for internal regression/backward compatibility, *)
(* but no other routine is needed to generate a Butcher tableau.             *)
(* A False simplifying switch means "not imposed", not its logical negation. *)
Clear[RK5SixButcherTableau];

RK5SixButcherTableau[input_Association] := Module[
 {flags,pars,validFlags,radau,c2,c3,d1,end,cleanFlags,
  routed,output,a,b,c,digits,good,hasGenericD1},
 flags=Lookup[input,"Assumptions",<||>];
 pars=Lookup[input,"FreeParameters",<||>];
 validFlags={"C2","C3","D1","C6EqualsOne","Radau"};
 If[!AssociationQ[flags]||!AssociationQ[pars]||
    Complement[Keys[flags],validFlags]=!={}||
    !And@@(MemberQ[{True,False},#]& /@ Values[flags]),
  Return["Case not covered by the implemented constructor."]];
 If[KeyExistsQ[input,"Chart"],
  Return["Case not covered by the implemented constructor."]];
 {c2,c3,d1,end,radau}=Lookup[flags,
   {"C2","C3","D1","C6EqualsOne","Radau"},False];
 cleanFlags=KeyDrop[flags,{"Radau"}];
 (* D(1) and c6=1 are equivalent on six-stage fifth-order tableaux. *)
 If[d1||end,cleanFlags=Join[cleanFlags,
    <|"D1"->True,"C6EqualsOne"->True|>]];
 (* The Radau support is selected explicitly, never inferred from           *)
 (* an otherwise unconstrained, unimplemented case.                       *)
 If[radau,
  If[c2||c3||d1||end,
    Return["Case not covered by the implemented constructor."]];
  routed=Join[input,<|"Assumptions"->cleanFlags|>];
  ,
  If[KeyExistsQ[input,"RadauStratum"]||
     KeyExistsQ[input,"Orientation"]&&
       !MemberQ[{1,-1},Lookup[input,"Orientation",1]]||
     (!c2&&!c3&&!d1&&!end)||
     (c3&&!c2)||
     (c3&&!d1&&!end),
    Return["Case not covered by the implemented constructor."]];
  routed=Join[input,<|"Assumptions"->cleanFlags|>];
 ];
 (* The presence of b2 selects the general D(1) quadratic branch;            *)
 (* the exact v3-input branch is selected otherwise. No Chart option.        *)
 hasGenericD1=!radau&&!c2&&(d1||end)&&
     KeyExistsQ[pars,"b2"];
 output=Quiet[Check[
   If[hasGenericD1,RK5SixD1GeneralChart[routed],
      RK5SixConstruct[routed]],$Failed]];
 (* "Diagnostics"->True returns the full internal result (an Association
    or a Failure object with the reason) instead of the bare {b,A,c}. *)
 If[TrueQ[Lookup[input,"Diagnostics",False]],Return[output]];
 If[!AssociationQ[output],
  Return["Case not covered by the implemented constructor."]];
 good=TrueQ[Lookup[output,"AllExact",False]]||
      TrueQ[Lookup[output,"NumericallyCertified",False]];
 If[!good,
  Return["Case not covered by the implemented constructor."]];
 {a,b,c}=Lookup[output,{"A","b","c"}];
 If[!And@@{MatrixQ[a],VectorQ[b],VectorQ[c],
            Dimensions[a]==={6,6},Length[b]===6,Length[c]===6},
  Return["Case not covered by the implemented constructor."]];
 digits=Lookup[input,"DisplayDigits",Automatic];
 If[IntegerQ[digits]&&digits>=3,
  a=N[a,digits];b=N[b,digits];c=N[c,digits]];
 (* Native, directly reusable Wolfram Language lists: {b,A,c}. *)
 {b,a,c}
];

(* No-argument interactive selection: Mathematica FrontEnd prompts for       *)
(* simplifying assumptions and only the parameters of the selected chart.   *)
RK5SixButcherTableau[] := Module[
 {wanted={"C2","C3","D1","C6EqualsOne","Radau"},
  flags=<||>,name,answer,c2,c3,d1,end,radau,stratum=None,orientation=1,
  pars=<||>,required={},root="Minus",choice,val,txt,prec=60,opts=<||>},
 Do[
  answer=ChoiceDialog["Impose "<>name<>"?",
      {"Yes"->True,"No"->False}];
  If[!MemberQ[{True,False},answer],
     Return["Case not covered by the implemented constructor."]];
  AssociateTo[flags,name->answer],{name,wanted}];
 {c2,c3,d1,end,radau}=Lookup[flags,
  {"C2","C3","D1","C6EqualsOne","Radau"}];
 If[radau,
  If[c2||c3||d1||end,
    Return["Case not covered by the implemented constructor."]];
  orientation=ChoiceDialog["Radau orientation",
       {"Plus"->1,"Minus"->-1}];
  stratum=ChoiceDialog["Radau support",
      {"Generic"->None,"c3=0, c2=xi"->"C3Zero",
       "c3=c2=xi"->"C3EqualsC2"}];
  If[!MemberQ[{1,-1},orientation]||
     !MemberQ[{None,"C3Zero","C3EqualsC2"},stratum],
     Return["Case not covered by the implemented constructor."]];
  required=If[stratum===None,{"c2","c3"},{"v3"}];
  opts=<|"Orientation"->orientation|>;
  If[stratum=!=None,AssociateTo[opts,"RadauStratum"->stratum]];
  ,
  Which[
   c2&&(d1||end)&&c3,
      required={"c2","c4","c5"},
   c2&&(d1||end),
      choice=ChoiceDialog["Select C(2), D(1) parameter chart",
       {"c3=c2 (four free parameters)"->"Repeated",
        "General five-parameter chart"->"General"}];
      required=Switch[choice,"Repeated",
        {"c2","c4","c5","a43"},"General",
        {"c2","c3","c4","c5","a43"},_,{}],
   c2&&!d1&&!end&&!c3,
      required={"c2","c3","c5","c6"},
   !c2&&!c3&&(d1||end),
      choice=ChoiceDialog["Select D(1) parameter chart",
         {"b2=0: specify v3"->"FixedB2",
          "Free b2: quadratic branch"->"FreeB2"}];
      required=Switch[choice,"FixedB2",
        {"c2","c3","c4","v3","a43"},"FreeB2",
        {"c2","c3","c4","c5","b2","a43"},_,{}];
      If[choice==="FreeB2",
         root=ChoiceDialog["Choose quadratic root",
              {"Minus"->"Minus","Plus"->"Plus"}];
         If[!MemberQ[{"Minus","Plus"},root],
          Return["Case not covered by the implemented constructor."]];
         opts=<|"Root"->root,"WorkingPrecision"->prec|>],
   True,Return["Case not covered by the implemented constructor."]
  ];
  If[required==={},
   Return["Case not covered by the implemented constructor."]]
 ];
 Do[
  txt=InputString["Exact value of "<>name<>
            " (e.g. 1/4 or Sqrt[6]):"];
  If[!StringQ[txt],
    Return["Case not covered by the implemented constructor."]];
  val=Quiet[Check[ToExpression[txt,InputForm],$Failed]];
  If[val===$Failed||!TrueQ[RK5SixExactInputQ[val]],
    Return["Case not covered: supply exact real parameters."]];
  AssociateTo[pars,name->val],{name,required}];
 RK5SixButcherTableau[Join[
    <|"Assumptions"->flags,"FreeParameters"->pars|>,opts]]
];


(* ===================================================================== *)
(* Exact data for ten  further restricted Radau word types.          *)
(* Keys are {word c2c3c4c5, orientation}; values are exact {b,v,w}.      *)
(* A is never stored: it is rebuilt by RK5SixRankSafeReconstruct.       *)
(* ===================================================================== *)
Clear[RK5SixRadauExtraData,RK5SixRadauWordString,RK5SixRadauExtraWitness,
  RK5SixRadauGroebnerExclusion,RK5SixBranchIWitness,RK5SixHistoricalExamples];

RK5SixRadauExtraData=<|
  {"x0yx",-1}->{{1/9,-5/2,0,(31430/766033)*6^(1/2) + 188885/1532066,53/18 - 1/36*6^(1/2),4428299/13788594 - 365447/27577188*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),-5/2,-3/25*6^(1/2) - 3/100,-10179/56150 - 5913/112300*6^(1/2),4995/42674 + (4671/85348)*6^(1/2)},
    {(1/300)*6^(1/2) + 1/60,221/180 - 161/180*6^(1/2),-1/60 - 1/300*6^(1/2),(739481/27577188)*6^(1/2) + 3323371/27577188,-221/180 + (161/180)*6^(1/2),-3323371/27577188 - 739481/27577188*6^(1/2)}},
  {"x0yx",1}->{{1/9,-5/2,0,188885/1532066 - 31430/766033*6^(1/2),(1/36)*6^(1/2) + 53/18,(365447/27577188)*6^(1/2) + 4428299/13788594},
    {0,-21/100 + (3/50)*6^(1/2),-5/2,-3/100 + (3/25)*6^(1/2),-10179/56150 + (5913/112300)*6^(1/2),4995/42674 - 4671/85348*6^(1/2)},
    {1/60 - 1/300*6^(1/2),221/180 + (161/180)*6^(1/2),-1/60 + (1/300)*6^(1/2),3323371/27577188 - 739481/27577188*6^(1/2),-161/180*6^(1/2) - 221/180,-3323371/27577188 + (739481/27577188)*6^(1/2)}},
  {"xxy0",-1}->{{1/90,0,4/9 - 1/36*6^(1/2),38/45 - 13/180*6^(1/2),1/10,-2/5 + (1/10)*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),0,0,0,0},
    {4/25 - 1/100*6^(1/2),0,0,-1/10,-4/25 + (1/100)*6^(1/2),1/10}},
  {"xxy0",1}->{{1/90,0,(1/36)*6^(1/2) + 4/9,(13/180)*6^(1/2) + 38/45,1/10,-2/5 - 1/10*6^(1/2)},
    {0,-21/100 + (3/50)*6^(1/2),0,0,0,0},
    {(1/100)*6^(1/2) + 4/25,0,0,-1/10,-4/25 - 1/100*6^(1/2),1/10}},
  {"xy0x",-1}->{{1/9,-5/2,(12124/124829)*6^(1/2) + 62593/249658,0,53/18 - 1/36*6^(1/2),435295/2246922 - 311635/4493844*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),-21/100 + (3/50)*6^(1/2),-5/2,-10179/56150 - 5913/112300*6^(1/2),(5859/22460)*6^(1/2) + 7317/11230},
    {-1/300 + (1/300)*6^(1/2),-433/180 + (163/180)*6^(1/2),161255/4493844 - 37595/4493844*6^(1/2),1/300 - 1/300*6^(1/2),433/180 - 163/180*6^(1/2),-161255/4493844 + (37595/4493844)*6^(1/2)}},
  {"xy0x",1}->{{1/9,-5/2,2885/12434 - 430/6217*6^(1/2),0,(1/36)*6^(1/2) + 53/18,(9263/223812)*6^(1/2) + 23771/111906},
    {0,-21/100 + (3/50)*6^(1/2),-3/20,-5/2,-10179/56150 + (5913/112300)*6^(1/2),3213/11230 - 2349/22460*6^(1/2)},
    {1/300 - 1/300*6^(1/2),-43/36 - 11/36*6^(1/2),13459/223812 - 1049/223812*6^(1/2),-1/300 + (1/300)*6^(1/2),(11/36)*6^(1/2) + 43/36,-13459/223812 + (1049/223812)*6^(1/2)}},
  {"xyx0",-1}->{{1/90,0,38/45 - 13/180*6^(1/2),4/9 - 1/36*6^(1/2),1/10,-2/5 + (1/10)*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),0,0,0,0},
    {2/95 + (13/380)*6^(1/2),0,-1/10,0,-13/380*6^(1/2) - 2/95,1/10}},
  {"xyx0",1}->{{1/90,0,(13/180)*6^(1/2) + 38/45,(1/36)*6^(1/2) + 4/9,1/10,-2/5 - 1/10*6^(1/2)},
    {0,-21/100 + (3/50)*6^(1/2),0,0,0,0},
    {2/95 - 13/380*6^(1/2),0,-1/10,0,-2/95 + (13/380)*6^(1/2),1/10}},
  {"xyyx",-1}->{{1/9,0,0,38/45 - 13/180*6^(1/2),4/9 - 1/36*6^(1/2),-2/5 + (1/10)*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),33/380 - 9/190*6^(1/2),0,0,0},
    {0,0,0,-1/10,0,1/10}},
  {"xyyx",1}->{{1/9,0,0,(13/180)*6^(1/2) + 38/45,(1/36)*6^(1/2) + 4/9,-2/5 - 1/10*6^(1/2)},
    {0,-21/100 + (3/50)*6^(1/2),33/380 + (9/190)*6^(1/2),0,0,0},
    {0,0,0,-1/10,0,1/10}},
  {"y0xx",-1}->{{1/9,-5/2,0,188885/1532066 - 31430/766033*6^(1/2),(365447/27577188)*6^(1/2) + 4428299/13788594,(1/36)*6^(1/2) + 53/18},
    {0,-21/100 + (3/50)*6^(1/2),-5/2,-3/100 + (3/25)*6^(1/2),4995/42674 - 4671/85348*6^(1/2),-10179/56150 + (5913/112300)*6^(1/2)},
    {-1/300 + (1/300)*6^(1/2),(11/36)*6^(1/2) + 43/36,1/300 - 1/300*6^(1/2),-759167/27577188 + (660737/27577188)*6^(1/2),759167/27577188 - 660737/27577188*6^(1/2),-43/36 - 11/36*6^(1/2)}},
  {"y0xx",1}->{{1/9,-5/2,0,(31430/766033)*6^(1/2) + 188885/1532066,4428299/13788594 - 365447/27577188*6^(1/2),53/18 - 1/36*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),-5/2,-3/25*6^(1/2) - 3/100,4995/42674 + (4671/85348)*6^(1/2),-10179/56150 - 5913/112300*6^(1/2)},
    {-1/300*6^(1/2) - 1/300,43/36 - 11/36*6^(1/2),1/300 + (1/300)*6^(1/2),-660737/27577188*6^(1/2) - 759167/27577188,759167/27577188 + (660737/27577188)*6^(1/2),-43/36 + (11/36)*6^(1/2)}},
  {"yx0x",-1}->{{1/9,-5/2,2885/12434 - 430/6217*6^(1/2),0,(9263/223812)*6^(1/2) + 23771/111906,(1/36)*6^(1/2) + 53/18},
    {0,-21/100 + (3/50)*6^(1/2),-3/20,-5/2,3213/11230 - 2349/22460*6^(1/2),-10179/56150 + (5913/112300)*6^(1/2)},
    {-1/300 + (1/300)*6^(1/2),(11/36)*6^(1/2) + 43/36,-13459/223812 + (1049/223812)*6^(1/2),1/300 - 1/300*6^(1/2),13459/223812 - 1049/223812*6^(1/2),-43/36 - 11/36*6^(1/2)}},
  {"yx0x",1}->{{1/9,-5/2,(12124/124829)*6^(1/2) + 62593/249658,0,435295/2246922 - 311635/4493844*6^(1/2),53/18 - 1/36*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),-21/100 + (3/50)*6^(1/2),-5/2,(5859/22460)*6^(1/2) + 7317/11230,-10179/56150 - 5913/112300*6^(1/2)},
    {-1/300*6^(1/2) - 1/300,43/36 - 11/36*6^(1/2),-135529/4493844 - 11869/4493844*6^(1/2),1/300 + (1/300)*6^(1/2),(11869/4493844)*6^(1/2) + 135529/4493844,-43/36 + (11/36)*6^(1/2)}},
  {"yxx0",-1}->{{1/9,-5/2,327001/1201786 - 57668/600893*6^(1/2),(1475155/21632148)*6^(1/2) + 1864135/10816074,0,(1/36)*6^(1/2) + 53/18},
    {0,-21/100 + (3/50)*6^(1/2),33/380 + (9/190)*6^(1/2),3105/2246 - 12879/22460*6^(1/2),-5/2,-10179/56150 + (5913/112300)*6^(1/2)},
    {-1/300 + (1/300)*6^(1/2),(11/36)*6^(1/2) + 43/36,230419/21632148 + (249541/21632148)*6^(1/2),-249541/21632148*6^(1/2) - 230419/21632148,1/300 - 1/300*6^(1/2),-43/36 - 11/36*6^(1/2)}},
  {"yxx0",1}->{{1/9,-5/2,(57668/600893)*6^(1/2) + 327001/1201786,1864135/10816074 - 1475155/21632148*6^(1/2),0,53/18 - 1/36*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),33/380 - 9/190*6^(1/2),3105/2246 + (12879/22460)*6^(1/2),-5/2,-10179/56150 - 5913/112300*6^(1/2)},
    {-1/300*6^(1/2) - 1/300,43/36 - 11/36*6^(1/2),230419/21632148 - 249541/21632148*6^(1/2),-230419/21632148 + (249541/21632148)*6^(1/2),1/300 + (1/300)*6^(1/2),-43/36 + (11/36)*6^(1/2)}},
  {"yxy0",-1}->{{1/90,0,4/9 - 1/36*6^(1/2),38/45 - 13/180*6^(1/2),1/10,-2/5 + (1/10)*6^(1/2)},
    {0,-21/100 + (3/50)*6^(1/2),0,0,0,0},
    {4/25 - 1/100*6^(1/2),0,0,-1/10,-4/25 + (1/100)*6^(1/2),1/10}},
  {"yxy0",1}->{{1/90,0,(1/36)*6^(1/2) + 4/9,(13/180)*6^(1/2) + 38/45,1/10,-2/5 - 1/10*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),0,0,0,0},
    {(1/100)*6^(1/2) + 4/25,0,0,-1/10,-4/25 - 1/100*6^(1/2),1/10}},
  {"yyx0",-1}->{{1/90,0,38/45 - 13/180*6^(1/2),4/9 - 1/36*6^(1/2),1/10,-2/5 + (1/10)*6^(1/2)},
    {0,-21/100 + (3/50)*6^(1/2),0,0,0,0},
    {2/95 + (13/380)*6^(1/2),0,-1/10,0,-13/380*6^(1/2) - 2/95,1/10}},
  {"yyx0",1}->{{1/90,0,(13/180)*6^(1/2) + 38/45,(1/36)*6^(1/2) + 4/9,1/10,-2/5 - 1/10*6^(1/2)},
    {0,-21/100 - 3/50*6^(1/2),0,0,0,0},
    {2/95 - 13/380*6^(1/2),0,-1/10,0,-2/95 + (13/380)*6^(1/2),1/10}}
|>;

RK5SixRadauWordString[c_List] := Module[{y,x},
 y=c[[6]];x=Together[6/5-y];
 StringJoin[Table[Which[RK5SixZeroQ[c[[i]]],"0",
   RK5SixZeroQ[c[[i]]-x],"x",RK5SixZeroQ[c[[i]]-y],"y",True,"?"],{i,2,5}]]];

RK5SixRadauExtraWitness[c_List] := Module[{y,orient,word,data,rec},
 If[Length[c]!=6 || !And@@(RK5SixExactInputQ/@c),
  Return[Failure["ExactNodes",<||>]]];
 y=c[[6]];
 orient=Which[RK5SixZeroQ[y-(6+Sqrt[6])/10],1,
              RK5SixZeroQ[y-(6-Sqrt[6])/10],-1,True,0];
 If[orient===0,Return[Failure["UnsupportedRadauWord",<||>]]];
 word=RK5SixRadauWordString[c];
 data=Lookup[RK5SixRadauExtraData,Key[{word,orient}],Missing[]];
 If[MissingQ[data],Return[Failure["UnsupportedRadauWord",<|"Word"->word|>]]];
 rec=RK5SixRankSafeReconstruct[<|"c"->c,"b"->data[[1]],
    "v"->data[[2]],"w"->data[[3]]|>];
 If[!AssociationQ[rec]||!TrueQ[rec["AllExact"]],
  Return[Failure["ReconstructionFailed",<|"Word"->word,"Result"->rec|>]]];
 Join[rec,<|"Chart"->"RadauExtraExact","Word"->word,
   "Orientation"->orient|>]
];

(* Reduced polynomial system of a restricted Radau word.  With three
   distinct nodes 0,x,y the moment equations are equivalent to grouped
   identities: grouped weights equal the Radau weights, and grouped sums
   of b_i v_i and of w_i vanish at each node.  Together with b^T v^2=0,
   w^T v=w^T C v=0, the boundary relations and M h=r (Theorem 2.1) they are
   equivalent to the 17 order conditions.  s stands for +-Sqrt[6] and is
   kept symbolic with s^2=6, so one computation covers both orientations.
   z*b6=1 encodes b6 != 0. *)
RK5SixRadauGroebnerExclusion[c_List] := Module[
 {word,chars,s,xx,yy,val,cc,grp,bb,vv,ww,hh,z,eqs,p,s3,q,r,t,
  W4,W5,G4,G5,V3,V4,S3,S4,M,rhs,vars,gb},
 If[Length[c]!=6 || !And@@(RK5SixExactInputQ/@c),Return[False]];
 word=RK5SixRadauWordString[c];
 If[StringContainsQ[word,"?"],Return[False]];
 chars=Join[{"0"},Characters[word],{"y"}];
 xx=(6-s)/10; yy=(6+s)/10;
 val=<|"0"->0,"x"->xx,"y"->yy|>;
 grp=<|"0"->1/9,"x"->(16+s)/36,"y"->(16-s)/36|>;
 cc=val/@chars;
 bb=Array[Symbol["RK5SixStageConstructor`Private`gbB"<>ToString[#]]&,6];
 ww=Array[Symbol["RK5SixStageConstructor`Private`gbW"<>ToString[#]]&,6];
 vv=Join[{0,-cc[[2]]^2/2},
   Array[Symbol["RK5SixStageConstructor`Private`gbV"<>ToString[#+2]]&,4]];
 hh=Array[Symbol["RK5SixStageConstructor`Private`gbH"<>ToString[#]]&,3];
 eqs={s^2-6};
 Do[With[{ids=Flatten[Position[chars,g]]},
   If[ids=!={},
    eqs=Join[eqs,{Total[bb[[ids]]]-grp[g],Total[ww[[ids]]],
       Total[bb[[ids]] vv[[ids]]]}]]],{g,{"0","x","y"}}];
 eqs=Join[eqs,{ww[[6]]-bb[[6]](cc[[6]]-1),bb.(vv^2),ww.vv,ww.(cc vv),
   z bb[[6]]-1}];
 {p,s3,q,r,t}=cc[[2;;6]];
 W4=ww[[4]]+bb[[4]](1-t);W5=ww[[5]]+bb[[5]](1-t);
 G4=bb[[4]](q-t);G5=bb[[5]](r-t);
 V3=vv[[3]]+p s3/2;V4=vv[[4]]+p q/2;S3=s3(s3-p);S4=q(q-p);
 M={{W4 V3,W5 V3,W5 V4},{G4 V3,G5 V3,G5 V4},
    {W4 S3,W5 S3,W5 S4},{G4 S3,G5 S3,G5 S4}};
 rhs={p(1-t)/12,p(3-4t)/48,(1-t)(1-2p)/12,(8-15p-10t(1-2p))/120};
 eqs=Expand[Join[eqs,M.hh-rhs]];
 vars=Join[bb,Drop[vv,2],ww,hh,{z,s}];
 gb=TimeConstrained[GroebnerBasis[eqs,vars,
     CoefficientDomain->Rationals],600,$Aborted];
 TrueQ[gb==={1}]
];

(* ===================================================================== *)
(* Exact Branch I witness  (generic c6 != 1 family, b1 != 1/9).       *)
(* Free data: c2=3/20, c3=21/50, c4=11/25, c6=9/10.  The Branch I        *)
(* constraint is quadratic in c5; the chosen root and all coefficients   *)
(* lie in Q(Sqrt[3089]).  b1, v3, v4 are prescribed; every other datum is *)
(* obtained from linear moment equations, and A from the rank-safe      *)
(* reconstruction.  Nothing beyond these four numbers is stored.        *)
(* ===================================================================== *)
RK5SixBranchIWitness[] := Module[
 {r=Sqrt[3089],c,b,b1,v,w,v3,v4,v56,wsys,wrhs,wsol,rec,cond,zq},
 zq=RK5SixZeroQ;
 c={0,3/20,21/50,11/25,16089987/32121770+41952/16060885 r,9/10};
 b1=4034569145/122787045612+36947039/122787045612 r;
 v3=1179/86000+243/430000 r;
 v4=59037/1256000+7337/6280000 r;
 b=Join[{b1},Simplify[LinearSolve[Table[c[[i]]^k,{k,0,4},{i,2,6}],
    Table[1/(k+1)-If[k==0,b1,0],{k,0,4}],ZeroTest->zq]]];
 v={0,-c[[2]]^2/2,v3,v4};
 v56=Simplify[LinearSolve[{{b[[5]],b[[6]]},{b[[5]]c[[5]],b[[6]]c[[6]]}},
   -{b[[;;4]].v,(b[[;;4]] c[[;;4]]).v},ZeroTest->zq]];
 v=Join[v,v56];
 (* w1..w5 from w.c^k=0 (k=0..3) and w.v=0, with w6=b6(c6-1). *)
 wsys=Join[Table[If[k==0,ConstantArray[1,5],c[[;;5]]^k],{k,0,3}],
   {v[[;;5]]}];
 wrhs=-b[[6]](c[[6]]-1) Join[Table[If[k==0,1,c[[6]]^k],{k,0,3}],{v[[6]]}];
 wsol=Simplify[LinearSolve[wsys,wrhs,ZeroTest->zq]];
 w=Append[wsol,b[[6]](c[[6]]-1)];
 rec=RK5SixRankSafeReconstruct[<|"c"->c,"b"->b,"v"->v,"w"->w|>];
 If[!AssociationQ[rec],Return[rec]];
 cond=<|
  "C6NotOne"->!zq[c[[6]]-1],
  "B1NotOneNinth"->!zq[b[[1]]-1/9],
  "AllWeightsNonzero"->And@@(!zq[#]&/@b[[2;;6]]),
  "DistinctNonzeroNodes"->RK5SixDistinctQ[c[[2;;6]]]&&
     And@@(!zq[#]&/@c[[2;;6]]),
  "RankThree"->rec["RankM"]===3,
  "C5QuadraticRoot"->zq[64243540 c[[5]]^2-64359948 c[[5]]+14765157]|>;
 Join[rec,<|"Chart"->"BranchIWitness","BranchIConditions"->cond|>]
];

(* ===================================================================== *)
(* Seven historical  propagators from free parameters.               *)
(* Five are compared exactly with published coefficients.               *)
(* ===================================================================== *)
RK5SixHistoricalExamples[] := Module[
 {mk,flagsC2,flagsC2D1,flagsC3,flagsD1,runs,ref,cmp,ok},
 flagsC2=<|"C2"->True,"C3"->False,"D1"->False,"C6EqualsOne"->False,"Radau"->False|>;
 flagsC2D1=<|"C2"->True,"C3"->False,"D1"->True,"C6EqualsOne"->True,"Radau"->False|>;
 flagsC3=<|"C2"->True,"C3"->True,"D1"->True,"C6EqualsOne"->True,"Radau"->False|>;
 flagsD1=<|"C2"->False,"C3"->False,"D1"->True,"C6EqualsOne"->True,"Radau"->False|>;
 mk[f_,p_,o_:<||>]:=RK5SixButcherTableau[Join[<|"Assumptions"->f,"FreeParameters"->p|>,o]];
 runs=<|
  "Kutta1"->mk[flagsC2,<|"c2"->1/5,"c3"->2/5,"c5"->3/5,"c6"->4/5|>],
  "Butcher236a"->mk[flagsC2D1,<|"c2"->1/4,"c4"->1/2,"c5"->3/4,"a43"->1/2|>],
  "Fehlberg45"->mk[flagsC2,<|"c2"->1/4,"c3"->3/8,"c5"->1,"c6"->1/2|>],
  "CashKarp"->mk[flagsC2,<|"c2"->1/5,"c3"->3/10,"c5"->1,"c6"->7/8|>],
  "DormandPrince"->mk[flagsC3,<|"c2"->1/5,"c4"->4/5,"c5"->8/9|>],
  "PapakostasPapageorgiou"->mk[flagsC2D1,<|"c2"->9/40,"c3"->21/64,
     "c4"->17/18,"c5"->90/91,"a43"->1641520/321489|>],
  "Tsit5"->mk[flagsD1,<|"c2"->161/1000,"c3"->327/1000,"c4"->9/10,
     "c5"->98002554090450968573/10^20,"b2"->1/100,
     "a43"->436229543286958141102/10^20|>,
     <|"Root"->"Minus","WorkingPrecision"->60|>]
 |>;
 ref=<|
  "Kutta1"->{{17/144,0,25/36,1/72,-25/72,25/48},
    {{0,0,0,0,0,0},{1/5,0,0,0,0,0},{0,2/5,0,0,0,0},{9/4,-5,15/4,0,0,0},
     {-63/100,9/5,-13/20,2/25,0,0},{-6/25,4/5,2/15,8/75,0,0}},
    {0,1/5,2/5,1,3/5,4/5}},
  "Butcher236a"->{{7/90,0,16/45,2/15,16/45,7/90},
    {{0,0,0,0,0,0},{1/4,0,0,0,0,0},{1/8,1/8,0,0,0,0},{0,0,1/2,0,0,0},
     {3/16,-3/8,3/8,9/16,0,0},{-3/7,8/7,6/7,-12/7,8/7,0}},
    {0,1/4,1/4,1/2,3/4,1}},
  "Fehlberg45"->{{16/135,0,6656/12825,28561/56430,-9/50,2/55},
    {{0,0,0,0,0,0},{1/4,0,0,0,0,0},{3/32,9/32,0,0,0,0},
     {1932/2197,-7200/2197,7296/2197,0,0,0},
     {439/216,-8,3680/513,-845/4104,0,0},
     {-8/27,2,-3544/2565,1859/4104,-11/40,0}},
    {0,1/4,3/8,12/13,1,1/2}},
  "CashKarp"->{{37/378,0,250/621,125/594,0,512/1771},
    {{0,0,0,0,0,0},{1/5,0,0,0,0,0},{3/40,9/40,0,0,0,0},
     {3/10,-9/10,6/5,0,0,0},{-11/54,5/2,-70/27,35/27,0,0},
     {1631/55296,175/512,575/13824,44275/110592,253/4096,0}},
    {0,1/5,3/10,3/5,1,7/8}},
  "DormandPrince"->{{35/384,0,500/1113,125/192,-2187/6784,11/84},
    {{0,0,0,0,0,0},{1/5,0,0,0,0,0},{3/40,9/40,0,0,0,0},
     {44/45,-56/15,32/9,0,0,0},
     {19372/6561,-25360/2187,64448/6561,-212/729,0,0},
     {9017/3168,-355/33,46732/5247,49/176,-5103/18656,0}},
    {0,1/5,3/10,4/5,8/9,1}}
 |>;
 cmp=Association@KeyValueMap[#1->(ListQ[runs[#1]]&&
     Together[Flatten[runs[#1]-#2]]===ConstantArray[0,Length[Flatten[#2]]])&,ref];
 ok=And@@Values[cmp]&&ListQ[runs["PapakostasPapageorgiou"]]&&
    ListQ[runs["Tsit5"]];
 <|"AllExact"->ok,"ExactComparisons"->cmp,"Tableaux"->runs|>
];


(* ===================================================================== *)
(* Representatives of the table  of verified branch data.            *)
(* Each row stores exact (c,b,v,w) and x=(a43,a53,a54).  The function    *)
(* checks boundary and moment equations, M x = r, rank M, all 17 order  *)
(* conditions, row sums, and the key invariants displayed in the table.  *)
(* Parameters not displayed in the table: a43=1/2 (III, IV-C1c, V-C2);  *)
(* b6=1/10 (V-C1); b6=1/5 and sigma=+Sqrt[6] (V-E).  The Branch I row   *)
(* is produced by RK5SixBranchIWitness[].                                *)
(* ===================================================================== *)
Clear[RK5SixAllZeroQ];
RK5SixAllZeroQ[l_List] := And@@(RK5SixZeroQ/@l);
Clear[RK5SixTableData,RK5SixTableRow,RK5SixTableRepresentatives,
  RK5SixMr,RK5SixJacobianRankAt,RK5SixJacobianRankAtBranchI];

RK5SixMr[c_List,b_List,v_List,w_List] := Module[
 {p,s,q,r,t,W4,W5,G4,G5,V3,V4,S3,S4},
 {p,s,q,r,t}=c[[2;;6]];
 W4=w[[4]]+b[[4]](1-t);W5=w[[5]]+b[[5]](1-t);
 G4=b[[4]](q-t);G5=b[[5]](r-t);
 V3=v[[3]]+p s/2;V4=v[[4]]+p q/2;S3=s(s-p);S4=q(q-p);
 {{{W4 V3,W5 V3,W5 V4},{G4 V3,G5 V3,G5 V4},
   {W4 S3,W5 S3,W5 S4},{G4 S3,G5 S3,G5 S4}},
  {p(1-t)/12,p(3-4t)/48,(1-t)(1-2p)/12,(8-15p-10t(1-2p))/120}}
];

RK5SixTableData=<|
  "II"-><|"c"->{0,1/6,1/3,330/421,3/4,9/10},
    "b"->{1/9,-270/10913,49059/96730,31414372081/148351979898,736/17955,11500/74817},
    "v"->{0,-1/72,-1/828,2019/708964,3/736,-3/920},
    "w"->{0,-138/54565,1518/241825,37756941266/370879949745,-8096/89775,-1150/74817},
    "x"->{183623697/74618461,114345/36416,-117865265/1305768512},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},b[[1]]==1/9&&b[[2]]==-270/10913&&w[[1]]==0]|>,
  "III"-><|"c"->{0,1/5,2/5,3/5,4/5,1},
    "b"->{101/1152,175/1152,25/64,-25/576,425/1152,17/384},
    "v"->{0,-1/50,91/6550 - 3/6550*105^(1/2),-81/6550*105^(1/2) - 147/3275,-1211/55675 - 81/55675*105^(1/2),(9/2227)*105^(1/2) + 371/4454},
    "w"->{0,0,0,0,0,0},
    "x"->{1/2,5/17 + (9/85)*105^(1/2),7/17 - 3/85*105^(1/2)},
    "RankM"->2,
    "Invariants"->Function[{c,b,v,w},b[[2]]==175/1152&&RK5SixAllZeroQ[w]&&!RK5SixAllZeroQ[v[[3;;6]]]]|>,
  "IV-A1"-><|"c"->{0,1/5,1/2,3/5 - 1/10*6^(1/2),4/5,(1/10)*6^(1/2) + 3/5},
    "b"->{1/9,0,0,(1/36)*6^(1/2) + 4/9,0,4/9 - 1/36*6^(1/2)},
    "v"->{0,-1/50,7/40 + (3/40)*6^(1/2),0,-38/3625 - 12/3625*6^(1/2),0},
    "w"->{5/144 - 1/48*6^(1/2),-5/108 + (5/108)*6^(1/2),10/27 - 4/27*6^(1/2),17/36 - 2/9*6^(1/2),-275/432 + (125/432)*6^(1/2),(-2/5 + (1/10)*6^(1/2))*(4/9 - 1/36*6^(1/2))},
    "x"->{11/25 - 13/75*6^(1/2),168/725 - 504/3625*6^(1/2),(1644/3625)*6^(1/2) + 4104/3625},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[b[[2]]]&&RK5SixZeroQ[b[[3]]]&&RK5SixZeroQ[b[[5]]]&&RK5SixZeroQ[b[[1]]-1/9]]|>,
  "IV-B2"-><|"c"->{0,1/6,1/3,3/4,4/5,9/10},
    "b"->{17/162,0,81/170,32/135,0,250/1377},
    "v"->{0,-1/72,0,0,0,0},
    "w"->{-1/1296,0,9/2380,-8/135,25/336,-25/1377},
    "x"->{135/64,882/625,224/1875},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[b[[2]]]&&RK5SixZeroQ[b[[5]]]&&RK5SixZeroQ[w[[2]]]&&RK5SixAllZeroQ[v[[3;;6]]]]|>,
  "IV-C1c"-><|"c"->{0,1/6,1/3,1/2,9/10,1},
    "b"->{1/9,0,27/68,1/6,125/306,-1/12},
    "v"->{0,-1/72,1/900,-1/200,3/1000,1/100},
    "w"->{0,0,0,0,0,0},
    "x"->{1/2,1173/1250,969/1250},
    "RankM"->2,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[b[[2]]]&&RK5SixZeroQ[b[[1]]-1/9]&&RK5SixAllZeroQ[w]&&!RK5SixAllZeroQ[v[[3;;6]]]]|>,
  "IV-C2b"-><|"c"->{0,1/6,1/3,330/421,4/5,127/140},
    "b"->{1/9,-12114/484849,139311/274258,31414372081/116034209226,0,220892000/1634006751},
    "v"->{0,-1/72,-1/828,2019/708964,1/460,-673/180320},
    "w"->{0,-13455/9212131,13455/3839612,-8581123015/67438685704,7475/54264,-1577800/125692827},
    "x"->{183623697/74618461,145236/71125,400741901/7650987375},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[b[[5]]]&&RK5SixZeroQ[b[[1]]-1/9]&&!RK5SixZeroQ[b[[2]]]]|>,
  "V-A1"-><|"c"->{0,1/6,1/3,330/421,3/4,0},
    "b"->{1/9,-8802/54565,19251/28450,31414372081/22753371150,-93472/89775,23/675},
    "v"->{0,-1/72,-1/828,2019/708964,3/736,-3/92},
    "w"->{0,6072/54565,-1518/14225,-1716224603/11376685575,16192/89775,-23/675},
    "x"->{183623697/74618461,114345/36416,-117865265/1305768512},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[c[[6]]]&&RK5SixZeroQ[b[[1]]-1/9]&&RK5SixZeroQ[w[[1]]]]|>,
  "V-A2"-><|"c"->{0,1/6,1/3,330/421,127/140,0},
    "b"->{11/180,-12114/484849,139311/274258,31414372081/116034209226,220892000/1634006751,1/20},
    "v"->{0,-1/72,-1/828,2019/708964,-673/180320,0},
    "w"->{1/20,0,0,0,0,-1/20},
    "x"->{183623697/74618461,-3959886183/1561336000,96537663517997/167954474856000},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[c[[6]]]&&RK5SixZeroQ[b[[1]]+b[[6]]-1/9]&&RK5SixZeroQ[v[[6]]]]|>,
  "V-A1 (r=3)"-><|"c"->{0,1/6,0,3/17,3/4,9/10},
    "b"->{1/9,-648/77,23/162,83521/9594,736/2457,5750/36531},
    "v"->{0,-1/72,-3/92,-15/1156,3/736,-3/920},
    "w"->{0,621/385,-23/405,-112999/71955,368/12285,-575/36531},
    "x"->{-23/4913,133/64,78897/1472},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[c[[3]]]&&RK5SixZeroQ[b[[1]]-1/9]&&!RK5SixAllZeroQ[w]]|>,
  "V-C1"-><|"c"->{0,1/6,1/3,330/421,127/140,127/140},
    "b"->{1/9,-12114/484849,139311/274258,31414372081/116034209226,574913249/16340067510,1/10},
    "v"->{0,-1/72,-1/828,2019/708964,-673/180320,-673/180320},
    "w"->{0,0,0,0,13/1400,-13/1400},
    "x"->{183623697/74618461,-3959886183/1561336000,96537663517997/167954474856000},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[c[[5]]-c[[6]]]&&RK5SixZeroQ[b[[1]]-1/9]&&RK5SixAllZeroQ[w[[1;;4]]]]|>,
  "V-C2"-><|"c"->{0,1/5,1/5,1/2,4/5,1},
    "b"->{1/16,1750/5927,-15125/2560464,8/27,125/432,1/16},
    "v"->{0,-1/50,2958/275,3/4,-24/25,2},
    "w"->{0,0,0,0,0,0},
    "x"->{1/2,-199234/148175,24/25},
    "RankM"->2,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[c[[2]]-c[[3]]]&&!RK5SixZeroQ[b[[2]]]&&RK5SixAllZeroQ[w]]|>,
  "V-E"-><|"c"->{0,3/5 - 1/10*6^(1/2),(1/10)*6^(1/2) + 3/5,3/5 - 1/10*6^(1/2),(1/10)*6^(1/2) + 3/5,(1/10)*6^(1/2) + 3/5},
    "b"->{1/9,0,0,(1/36)*6^(1/2) + 4/9,11/45 - 1/36*6^(1/2),1/5},
    "v"->{0,-21/100 + (3/50)*6^(1/2),-9/50*6^(1/2) - 33/100,0,0,0},
    "w"->{0,0,0,0,2/25 - 1/50*6^(1/2),-2/25 + (1/50)*6^(1/2)},
    "x"->{7/25 - 73/600*6^(1/2),1/5 - 1/120*6^(1/2),168/125 + (73/125)*6^(1/2)},
    "RankM"->3,
    "Invariants"->Function[{c,b,v,w},RK5SixZeroQ[b[[1]]-1/9]&&RK5SixZeroQ[b[[2]]]&&RK5SixZeroQ[b[[3]]]]|>
|>;

RK5SixTableRow[name_String] := Module[
 {d,c,b,v,w,x,M,rhs,A,res,mom,inv,Z,AllZ,one,checks},
 d=RK5SixTableData[name];
 If[!AssociationQ[d],Return[Failure["UnknownRow",<|"Row"->name|>]]];
 {c,b,v,w,x}=Lookup[d,{"c","b","v","w","x"}];
 Z=RK5SixZeroQ; AllZ=Function[l,And@@(RK5SixZeroQ/@l)];
 one=ConstantArray[1,6];
 {M,rhs}=RK5SixMr[c,b,v,w];
 A=RK5SixRebuildA[c,b,v,w,x];
 res=Together/@RK5SixOrderResiduals[A,b,c];
 mom=Join[
  {c[[1]],v[[1]],v[[2]]+c[[2]]^2/2,w[[6]]-b[[6]](c[[6]]-1)},
  Table[b.If[k==0,one,c^k]-1/(k+1),{k,0,4}],
  Table[b.(v If[k==0,one,c^k]),{k,0,2}],{b.(v^2)},
  Table[w.If[k==0,one,c^k],{k,0,3}],
  Table[w.(v If[k==0,one,c^k]),{k,0,1}]];
 inv=TrueQ[d["Invariants"][c,b,v,w]];
 checks=<|
  "BoundaryAndMoments"->AllZ[mom],
  "NonzeroPivots"->!Z[c[[2]]]&&!Z[b[[6]]],
  "LinearSystem"->AllZ[M.x-rhs],
  "RankM"->(MatrixRank[M,ZeroTest->RK5SixZeroQ]===d["RankM"]&&
     MatrixRank[Join[M,Transpose[{rhs}],2],ZeroTest->RK5SixZeroQ]===d["RankM"]),
  "ReconstructionV"->AllZ[A.c-c^2/2-v],
  "ReconstructionW"->AllZ[b.A+b(c-1)-w],
  "RowSums"->AllZ[A.one-c],
  "OrderFive17"->AllZ[res],
  "KeyInvariants"->inv|>;
 <|"Row"->name,"AllExact"->And@@(TrueQ/@Values[checks]),"Tests"->checks,
   "A"->A,"b"->b,"c"->c,"v"->v,"w"->w,"x"->x,"SeventeenResiduals"->res|>
];

RK5SixTableRepresentatives[] := Module[{rows,bI,all},
 bI=RK5SixBranchIWitness[];
 rows=Join[<|"I"->If[AssociationQ[bI],
      Join[bI,<|"AllExact"->TrueQ[bI["AllExact"]]&&
        TrueQ[And@@Values[bI["BranchIConditions"]]]|>],bI]|>,
   AssociationMap[RK5SixTableRow,Keys[RK5SixTableData]]];
 all=And@@(AssociationQ[#]&&TrueQ[#["AllExact"]]&/@Values[rows]);
 <|"AllExact"->all,
   "Summary"->(If[AssociationQ[#],TrueQ[#["AllExact"]],False]&/@rows),
   "Rows"->rows|>
];

(* Exact rank of the 17 x 21 Jacobian of the order conditions with respect
   to the 15 entries of A below the diagonal and the 6 weights.            *)
RK5SixJacobianRankAt[kA_List,kb_List] := Module[
 {aa,bb,positions,amat,cc,eq,variables,values,jac0,res,rk},
 aa=Table[Unique["aa"],{15}]; bb=Table[Unique["bb"],{6}];
 positions=Flatten[Table[{i,j},{i,2,6},{j,1,i-1}],1];
 amat=ConstantArray[0,{6,6}];
 Do[amat[[Sequence@@positions[[k]]]]=aa[[k]],{k,15}];
 cc=amat.ConstantArray[1,6];
 eq=RK5SixOrderResiduals[amat,bb,cc];
 variables=Join[aa,bb];
 values=Join[(Extract[kA,#]&/@positions),kb];
 jac0=Map[Together,Table[D[eq[[i]],variables[[j]]],{i,17},{j,21}]/.
     Thread[variables->values],{2}];
 res=Together/@(eq/.Thread[variables->values]);
 rk=MatrixRank[jac0,ZeroTest->RK5SixZeroQ];
 <|"Rank"->rk,"OrderFiveExact"->And@@(RK5SixZeroQ/@res),
   "TangentDimension"->21-rk,"Dimensions"->Dimensions[jac0]|>
];

RK5SixJacobianRankAtBranchI[] := Module[{w=RK5SixBranchIWitness[],r},
 If[!AssociationQ[w],Return[w]];
 r=RK5SixJacobianRankAt[w["A"],w["b"]];
 Join[r,<|"ExpectedRank"->17,"Rank17"->(r["Rank"]===17)|>]
];

(* ===================================================================== *)
(* Identities used in the proof of the endpoint theorem c6=1 <=> D(1),   *)
(* checked exactly on reconstructed tableaux.                            *)
(* ===================================================================== *)
Clear[RK5SixEndpointCheck,RK5SixEndpointIdentities];
RK5SixEndpointCheck[a_,b_,c_] := Module[
 {d=c[[2]],p,z,u,g,w,e=ConstantArray[1,6],cm=DiagonalMatrix[c],
  idm=IdentityMatrix[6],ids,delta,zq=RK5SixZeroQ},
 p=a.c; z=c^2-d c; u=(2-5 d) p-z; g=b.(cm-idm); w=b.(a+cm-idm);
 ids=<|"wTe"->w.e,"wTc"->w.c,"wTc2"->w.(c^2),"wTc3"->w.(c^3),
   "wTp"->w.p,"wTCp"->w.(c p),"wTAp"->w.(a.p),"wTAz"->w.(a.z),
   "gTAp+1/120"->g.(a.p)+1/120,"gTAu"->g.(a.u),
   "b(C-I)u-d/24"->(b (c-1)).u-d/24,"b(C-I)^2u"->(b (c-1)^2).u|>;
 delta=p[[3]] z[[4]]-p[[4]] z[[3]];
 <|"Identities"->AllTrue[Values[ids],zq],
   "EndpointEquivalence"->(zq[c[[6]]-1]===AllTrue[w,zq]),
   "DeltaNonzero"->!zq[delta],"c6"->c[[6]],"Delta"->delta|>
];
RK5SixEndpointIdentities[] := Module[{h,tabs,w,res},
 h=RK5SixHistoricalExamples[]["Tableaux"];
 w=RK5SixBranchIWitness[];
 tabs=Join[KeyTake[h,{"Kutta1","Butcher236a","Fehlberg45","CashKarp","DormandPrince"}],
   <|"BranchIWitness"->{w["b"],w["A"],w["c"]}|>];
 res=Map[RK5SixEndpointCheck[#[[2]],#[[1]],#[[3]]]&,tabs];
 <|"AllExact"->AllTrue[Values[res],
    TrueQ[#["Identities"]]&&TrueQ[#["EndpointEquivalence"]]&&TrueQ[#["DeltaNonzero"]]&],
   "Results"->res|>
];

(* A five-stage method of order four with c5=1 for which D(1) fails:     *)
(* the endpoint theorem does not extend to methods with surplus stages.  *)
Clear[RK5SixFiveStageCounterexample];
RK5SixFiveStageCounterexample[] := Module[{a,b,c,ac,res,w},
 a={{0,0,0,0,0},{1/3,0,0,0,0},{7/25,3/25,0,0,0},
    {-2817/33614,-22419/16807,71665/33614,0,0},{101/210,-11/35,1/2,1/3,0}};
 b={17/120,0,125/264,343/1320,1/8};
 c=Total[a,{2}]; ac=a.c;
 res={Total[b]-1,b.c-1/2,b.(c^2)-1/3,b.(c^3)-1/4,b.ac-1/6,
   (b c).ac-1/8,b.(a.(c^2))-1/12,b.(a.ac)-1/24};
 w=b.(a+DiagonalMatrix[c]-IdentityMatrix[5]);
 <|"A"->a,"b"->b,"c"->c,"OrderFourResiduals"->res,"w"->w,
   "Certified"->(c[[5]]===1&&AllTrue[res,#===0&]&&AnyTrue[w,#=!=0&])|>
];

(* ===================================================================== *)
(* Checks added in the revision: the scalar test for c6 != 1, the rank   *)
(* of Cassity's matrix K, a three-parameter family on three Radau nodes, *)
(* and tangent dimensions of strata at the representatives.              *)
(* ===================================================================== *)
Clear[RK5SixStratumTangentDimension,RK5SixCassityK,RK5SixRevisionChecks];

RK5SixStratumTangentDimension[kA_List,kb_List,cons_] := Module[
 {aa,bb,positions,amat,cc,eq,variables,values,jac0,rk},
 aa=Table[Unique["aa"],{15}]; bb=Table[Unique["bb"],{6}];
 positions=Flatten[Table[{i,j},{i,2,6},{j,1,i-1}],1];
 amat=ConstantArray[0,{6,6}];
 Do[amat[[Sequence@@positions[[k]]]]=aa[[k]],{k,15}];
 cc=amat.ConstantArray[1,6];
 eq=Join[RK5SixOrderResiduals[amat,bb,cc],Flatten[{cons[amat,bb,cc]}]];
 variables=Join[aa,bb];
 values=Join[(Extract[kA,#]&/@positions),kb];
 jac0=Map[Together,Table[D[eq[[i]],variables[[j]]],
     {i,Length[eq]},{j,21}]/.Thread[variables->values],{2}];
 rk=MatrixRank[jac0,ZeroTest->RK5SixZeroQ];
 21-rk
];

RK5SixCassityK[a_List,c_List] := Module[{p=a.c},
 {Table[c[[j]](c[[2]]-c[[j]]),{j,3,5}],
  Table[c[[j]]^2 (c[[2]]-c[[j]]),{j,3,5}],
  Table[2 p[[j]],{j,3,5}],
  Table[2 c[[j]] p[[j]],{j,3,5}]}
];

RK5SixRevisionChecks[] := Module[
 {zq=RK5SixZeroQ,allz,admissible,chiOf,solveFull,scalar,lob,radau,
  strata,expected,consts,jacB,checks},
 allz=Function[l,And@@(RK5SixZeroQ/@Flatten[{l}])];
 admissible=Function[{c,b,v,w},Module[{one=ConstantArray[1,6]},
   allz[Join[{c[[1]],v[[1]],v[[2]]+c[[2]]^2/2,w[[6]]-b[[6]](c[[6]]-1)},
     Table[b.If[k==0,one,c^k]-1/(k+1),{k,0,4}],
     Table[b.(v If[k==0,one,c^k]),{k,0,2}],{b.(v^2)},
     Table[w.If[k==0,one,c^k],{k,0,3}],
     Table[w.(v If[k==0,one,c^k]),{k,0,1}]]]]];
 chiOf=Function[{c,b,v,w},Module[{m,r,p,s,q,rr,t,g5,w5},
   {m,r}=RK5SixMr[c,b,v,w];
   {p,s,q,rr,t}=c[[2;;6]];
   g5=b[[5]](rr-t); w5=w[[5]]+b[[5]](1-t);
   s(s-p)(g5 r[[1]]-w5 r[[2]])-(v[[3]]+p s/2)(g5 r[[3]]-w5 r[[4]])]];
 (* closed-form solution of M x = r when Delta_W Delta_V != 0 *)
 solveFull=Function[{c,b,v,w},Module[{m,r,p,s,q,rr,t,w4,w5,g4,g5,
     v3,v4,s3,s4,dw,dv,a43,a53,a54},
   {m,r}=RK5SixMr[c,b,v,w];
   {p,s,q,rr,t}=c[[2;;6]];
   w4=w[[4]]+b[[4]](1-t); w5=w[[5]]+b[[5]](1-t);
   g4=b[[4]](q-t); g5=b[[5]](rr-t);
   v3=v[[3]]+p s/2; v4=v[[4]]+p q/2; s3=s(s-p); s4=q(q-p);
   dw=w4 g5-w5 g4; dv=v3 s4-v4 s3;
   a43=If[!zq[v3],(g5 r[[1]]-w5 r[[2]])/(dw v3),
          (g5 r[[3]]-w5 r[[4]])/(dw s3)];
   a53=(-s4(g4 r[[1]]-w4 r[[2]])+v4(g4 r[[3]]-w4 r[[4]]))/(dw dv);
   a54=(s3(g4 r[[1]]-w4 r[[2]])-v3(g4 r[[3]]-w4 r[[4]]))/(dw dv);
   {a43,a53,a54}]];
 (* 1. chi = 0 alone is not sufficient when c6 != 1 *)
 scalar=Table[Module[{x=(6-sg)/10,y=(6+sg)/10,bx=(16+sg)/36,
     by=(16-sg)/36,c,b,v,w,m,r},
   c={0,x,x,x,y,y}; b={1/9,0,0,bx,0,by};
   v={0,-x^2/2,-x^2/2,0,0,0}; w={0,0,0,0,by(1-y),by(y-1)};
   {m,r}=RK5SixMr[c,b,v,w];
   admissible[c,b,v,w]&&zq[chiOf[c,b,v,w]]&&
    MatrixRank[m,ZeroTest->zq]===1&&
    MatrixRank[Join[m,Transpose[{r}],2],ZeroTest->zq]===2],
   {sg,{Sqrt[6],-Sqrt[6]}}];
 (* 2. methods with c6 = 1 and rank K = 2 (Lobatto nodes, c4 = c5) *)
 lob=Table[Module[{c2,b5,a43,l1=(5-Sqrt[5])/10,l2=(5+Sqrt[5])/10,
     c,b,v,w,m,r,p,s,q,rr,t,g4,g5,v3,v4,s3,s4,dv,xx,yy,a,res},
   {c2,b5,a43}=pt;
   c={0,c2,l1,l2,l2,1}; b={1/12,0,5/12,5/12-b5,b5,1/12};
   v={0,-c2^2/2,0,0,0,0}; w={0,0,0,0,0,0};
   {m,r}=RK5SixMr[c,b,v,w];
   {p,s,q,rr,t}=c[[2;;6]];
   g4=b[[4]](q-t); g5=b[[5]](rr-t);
   v3=v[[3]]+p s/2; v4=v[[4]]+p q/2; s3=s(s-p); s4=q(q-p);
   dv=v3 s4-v4 s3;
   xx=(s4 r[[2]]-v4 r[[4]])/dv; yy=(-s3 r[[2]]+v3 r[[4]])/dv;
   a=RK5SixRebuildA[c,b,v,w,{a43,(xx-g4 a43)/g5,yy/g5}];
   res=RK5SixOrderResiduals[a,b,c];
   admissible[c,b,v,w]&&allz[res]&&allz[a.ConstantArray[1,6]-c]&&
    allz[b.a+b(c-1)]&&
    MatrixRank[RK5SixCassityK[a,c],ZeroTest->zq]===2],
   {pt,{{1/3,1/6,1/2},{1/5,1/4,-1}}}];
 (* 3. three-parameter family on the Radau word xxyx *)
 radau=Table[Module[{sg=Sqrt[6],x,y,bx,by,v2,v3,v5,s,b2,b3,b5,kap,k0,
     c,b,v,w,h,m,r,a,res,dim},
   {v3,v5,s}=pt;
   x=(6-sg)/10; y=(6+sg)/10; bx=(16+sg)/36; by=(16-sg)/36; v2=-x^2/2;
   {b2,b3,b5}=LinearSolve[{{1,1,1},{v2,v3,v5},{v2^2,v3^2,v5^2}},{bx,0,0}];
   c={0,x,x,y,x,y}; b={1/9,b2,b3,by-s,b5,s}; v={0,v2,v3,0,v5,0};
   w={0,kap(v3-v5),kap(v5-v2),s(1-y),kap(v2-v3),s(y-1)};
   k0=kap/.First[Solve[Together[chiOf[c,b,v,w]]==0,kap]];
   w=w/.kap->k0;
   h=solveFull[c,b,v,w];
   {m,r}=RK5SixMr[c,b,v,w];
   a=RK5SixRebuildA[c,b,v,w,h];
   res=RK5SixOrderResiduals[a,b,c];
   dim=RK5SixStratumTangentDimension[a,b,Function[{aa,bb,cc},cc[[2;;6]]]];
   admissible[c,b,v,w]&&allz[m.h-r]&&allz[res]&&
    allz[a.ConstantArray[1,6]-c]&&dim===3],
   {pt,{{1/7,-1/5,1/10},{2/9,1/3,1/6},{-1/4,1/8,1/5}}}];
 (* 4. tangent dimensions of strata at the table representatives *)
 expected=<|"II"->4,"III"->6,"IV-A1"->3,"IV-B2"->3,"IV-C1c"->5,
   "IV-C2b"->3,"V-A1"->3,"V-A2"->3,"V-A1 (r=3)"->3,"V-C1"->3,
   "V-C2"->5,"V-E"->3|>;
 consts=<|
   "II"->Function[{a,b,c},{b[[1]]-1/9}],
   "III"->Function[{a,b,c},{c[[6]]-1}],
   "IV-A1"->Function[{a,b,c},{b[[2]],b[[3]],b[[5]]}],
   "IV-B2"->Function[{a,b,c},{b[[2]],b[[5]]}],
   "IV-C1c"->Function[{a,b,c},{b[[2]],c[[6]]-1}],
   "IV-C2b"->Function[{a,b,c},{b[[5]]}],
   "V-A1"->Function[{a,b,c},{c[[6]]}],
   "V-A2"->Function[{a,b,c},{c[[6]],b[[1]]+b[[6]]-1/9}],
   "V-A1 (r=3)"->Function[{a,b,c},{c[[3]]}],
   "V-C1"->Function[{a,b,c},{c[[5]]-c[[6]]}],
   "V-C2"->Function[{a,b,c},{c[[2]]-c[[3]],c[[6]]-1}],
   "V-E"->Function[{a,b,c},c[[2;;6]]]|>;
 strata=Association@KeyValueMap[Function[{name,dimx},Module[{row,dim},
     row=RK5SixTableRow[name];
     dim=If[AssociationQ[row]&&TrueQ[row["AllExact"]],
       RK5SixStratumTangentDimension[row["A"],row["b"],consts[name]],
       $Failed];
     name->(dim===dimx)]],expected];
 jacB=RK5SixJacobianRankAtButcher236a[];
 checks=<|
  "ScalarTestNeedsDeltaWDeltaV"->And@@scalar,
  "RankKTwoFamily"->And@@lob,
  "RadauThreeParameterFamily"->And@@radau,
  "StratumTangentDimensions"->And@@Values[strata],
  "ButcherTangentDimension6"->AssociationQ[jacB]&&TrueQ[jacB["Rank15"]]|>;
 <|"AllExact"->And@@Values[checks],"Tests"->checks,
   "StratumDimensionChecks"->strata|>
];

End[];
EndPackage[];
