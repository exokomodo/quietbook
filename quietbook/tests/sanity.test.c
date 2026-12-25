#define SUMMA_TEST_IMPLEMENTATION
#include <komodo/km_cartridge.h>
#include <komodo/km_engine.h>
#include <simplogic/simplogic_kernel.h>
#include <summa/scheme/scheme.h>
#include <summa/test/test.h>

/* SUMMA_TEST_SCOPED_VALUE declares two variables from its type, so pointer types need a typedef. */
typedef KmCartridge* CartridgePtr;
typedef void*        KernelStatePtr;

static void test_engine_cartridge_and_simplogic_kernel(void) {
    KmEngine eng = {};
    SUMMA_TEST_ASSERT(km_engine_init(&eng, 64, 64, 1));

    SUMMA_TEST_SCOPED_VALUE(CartridgePtr, cart, km_cartridge_create(&eng), km_cartridge_destroy) {
        SUMMA_TEST_ASSERT_NOT_NULL(cart);
        char out[64]  = {};
        char err[256] = {};
        SUMMA_TEST_ASSERT_MSG(cart && km_cartridge_eval(cart, "(+ 1 2)", out, sizeof(out), err, sizeof(err)), err);
        SUMMA_TEST_ASSERT_EQ_STR("3", out);
    }

    const KmAppKernelVTable* const vtable = simplogic_kernel_vtable();
    SUMMA_TEST_ASSERT_NOT_NULL(vtable);
    if (vtable) {
        SUMMA_TEST_SCOPED_VALUE(KernelStatePtr, state, vtable->create(&eng, nullptr), vtable->destroy) {
            SUMMA_TEST_ASSERT_NOT_NULL(state);
        }
    }

    km_engine_free(&eng);
}

int main(int argc, char** argv) {
    summa_test_begin("sanity", argc, argv);
    SUMMA_TEST_RUN(test_engine_cartridge_and_simplogic_kernel);
    return summa_test_end();
}
