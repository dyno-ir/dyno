// Header guards explicitly unwanted!
#ifndef HEADER
#define HEADER enum LogicOps {
#endif

#ifndef FOOTER
#define FOOTER };
#endif

#ifndef ADD_OP
#define ADD_OP(x, ...) x
#endif

HEADER

ADD_OP(GRAPH_DEF, {.noCSE = true})
ADD_OP(GRAPH_INPUT, {.noCSE = true})
ADD_OP(GRAPH_OUTPUT, {.noCSE = true})

FOOTER

#undef HEADER
#undef FOOTER
#undef ADD_OP
