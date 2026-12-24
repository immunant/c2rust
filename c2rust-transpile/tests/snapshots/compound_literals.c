int static_single_int = (int) { 42 };
int *static_single_int_ptr = &((int) { 42 });
int *static_int_ptr_to_array = (int[]) { 42, 9001 };
volatile int *static_volatile_int_ptr_to_array = (int[]) { 42, 9001 };
int (*static_int_array_ptr)[2] = &(int[]) { 42, 9001 };
char *static_char_ptr_to_array = (char[]) { "hello" };
char (*static_char_array_ptr)[6] = &(char[]) { "hello" };

#define SINGLE_INT ((int) { 42 })
#define INT_ARRAY ((int[]) { 42, 9001 })
#define CHAR_ARRAY ((char[]) { "hello" })

void local_compound_literals() {
    int single_int = (int) { 42 };
    int *single_int_ptr = &((int) { 42 });
    int *int_ptr_to_array = (int[]) { 42, 9001 };
    char *char_ptr_to_array = (char[]) { "hello" };
    int (*int_array_ptr)[2] = &(int[]) { 42, 9001 };
    char (*char_array_ptr)[6] = &(char[]) { "hello" };

    int macro_single_int = SINGLE_INT;
    int *macro_single_int_ptr = &SINGLE_INT;
    int *macro_int_ptr_to_array = INT_ARRAY;
    char *macro_char_ptr_to_array = CHAR_ARRAY;
    int (*macro_int_array_ptr)[2] = &INT_ARRAY;
    char (*macro_char_array_ptr)[6] = &CHAR_ARRAY;
}

void deref_addrof(void) {
    int *p = *&(int[]){1, 2, 3};
}

// A static defined after the functions above must not reuse the names of their locals.
int *static_after_locals = &(int){ 42 };
