static inline void compiler_barrier(void) {
    __asm__ volatile ("" ::: "memory");
}
