// adolc_r.h
#include <cstdio>
#include <iostream>
#include <R_ext/Print.h>   // include system headers FIRST
#define printf Rprintf
#define puts(s) Rprintf("%s\n", s)
