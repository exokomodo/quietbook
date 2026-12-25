/*
 * The only translation unit that instantiates these summa libraries. Everything else (dron, scheme,
 * png, sfx, ...) is already compiled inside @summa; defining it again would duplicate symbols.
 */
#include <summa/scheme/scheme.h>

#define SUMMA_COLOR_IMPLEMENTATION
#include <summa/color/color.h>
#define SUMMA_COLOR_SCHEME_IMPLEMENTATION
#include <summa/color/color_scheme.h>

#define SUMMA_FUZZY_IMPLEMENTATION
#include <summa/fuzzy/fuzzy.h>
#define SUMMA_FUZZY_SCHEME_IMPLEMENTATION
#include <summa/fuzzy/fuzzy_scheme.h>

#define SUMMA_EXPR_IMPLEMENTATION
#include <summa/expr/expr.h>
#define SUMMA_EXPR_SCHEME_IMPLEMENTATION
#include <summa/expr/expr_scheme.h>

#define SUMMA_PDF_IMPLEMENTATION
#include <summa/pdf/pdf.h>
#define SUMMA_PDF_SCHEME_IMPLEMENTATION
#include <summa/pdf/pdf_scheme.h>

#define SUMMA_PATH_IMPLEMENTATION
#include <summa/path/path.h>
#define SUMMA_PATH_SCHEME_IMPLEMENTATION
#include <summa/path/path_scheme.h>
