// Header guards explicitly unwanted!
#ifndef HEADER
#define HEADER enum LogicOps {
#endif

#ifndef FOOTER
#define FOOTER };
#endif

#ifndef ADD_OP
#define ADD_OP(x) x
#endif

HEADER

ADD_OP(GRAPH_DEF)
ADD_OP(GRAPH_INPUT)
ADD_OP(GRAPH_OUTPUT)

FOOTER

#undef HEADER
#undef FOOTER
#undef ADD_OP
