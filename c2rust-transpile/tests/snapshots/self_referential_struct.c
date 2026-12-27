struct list {
    struct list *next;
};

int list_len(struct list *head) {
    int len = 0;
    for (struct list *it = head; it; it = it->next) {
        len++;
    }
    return len;
}
