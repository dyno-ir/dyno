// Header guards explicitly unwanted!

#ifndef HEADER
#define HEADER enum SCFOps {
#endif

#ifndef FOOTER
#define FOOTER };
#endif

#ifndef ADD_OP
#define ADD_OP(x, ...) x
#endif

HEADER

ADD_OP(EXEC_GRAPH)

ADD_OP(IF, {.noCSE = true})
ADD_OP(SWITCH, {.noCSE = true})

ADD_OP(CASE, {.noCSE = true})
ADD_OP(CASE_DEFAULT, {.noCSE = true})

ADD_OP(WHILE, {.noCSE = true})
ADD_OP(DO_WHILE, {.noCSE = true})
ADD_OP(FOR, {.noCSE = true})
ADD_OP(YIELD, {.noCSE = true})
ADD_OP(UNYIELD, {.noCSE = true})

ADD_OP(FUNCTION_DEF)
ADD_OP(PARAM, {.noCSE = true})
ADD_OP(RETURN, {.noCSE = true})
ADD_OP(CALL, {.noCSE = true})

ADD_OP(ADD)
ADD_OP(SUB)
ADD_OP(MUL)
ADD_OP(UDIV)
ADD_OP(SDIV)
ADD_OP(UMOD)
ADD_OP(SMOD)

ADD_OP(AND)
ADD_OP(OR)
ADD_OP(XOR)
ADD_OP(NOT)

ADD_OP(SLL)
ADD_OP(SRL)
ADD_OP(SRA)

ADD_OP(SEXT)
ADD_OP(ZEXT)
ADD_OP(ANYEXT)
ADD_OP(TRUNC)

// must be same order as ICmpPred. maybe predicate in custom field?
ADD_OP(ICMP_EQ)
ADD_OP(ICMP_NE)
ADD_OP(ICMP_CEQ) // verilog case equality
ADD_OP(ICMP_CNE)
ADD_OP(ICMP_WEQ) // verilog wildcard equality
ADD_OP(ICMP_WNE)
ADD_OP(ICMP_CZEQ) // verilog wildcard casez equality
ADD_OP(ICMP_CZNE)
ADD_OP(ICMP_CXEQ) // verilog wildcard casex equality
ADD_OP(ICMP_CXNE)
ADD_OP(ICMP_ULT)
ADD_OP(ICMP_SLT)
ADD_OP(ICMP_ULE)
ADD_OP(ICMP_SLE)
ADD_OP(ICMP_UGT)
ADD_OP(ICMP_SGT)
ADD_OP(ICMP_UGE)
ADD_OP(ICMP_SGE)

ADD_OP(ASSERT, {.noCSE = true})
ADD_OP(ASSUME, {.noCSE = true})

FOOTER

#undef HEADER
#undef FOOTER
#undef ADD_OP
