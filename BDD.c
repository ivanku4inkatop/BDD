#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>

#define HASH_SIZE 1000


typedef struct BDDNode{
    int var_index;
    struct BDDNode *low;
    struct BDDNode *high;
    char value;
} BDDNode;

typedef struct BDD{
    int num_vars;
    int size;
    BDDNode *root;
    char *order;
} BDD;

typedef struct Term{
    char symbols[20];
    bool negations[20];
    int num_symbols;
    struct Term *next;
} Term;

typedef struct HashEntry{
    int var_index;
    BDDNode *low;
    BDDNode *high;
    BDDNode *node;
    struct HashEntry *next;
} HashEntry;

typedef struct HashTable{
    HashEntry **table;
    int size;
} HashTable;


HashTable *create_hash_table(){
    int size = HASH_SIZE;

    HashTable *hashTable = malloc(sizeof(HashTable));
    hashTable->size = size;
    hashTable->table = calloc(size, sizeof(HashEntry*));
    return hashTable;
}

unsigned int hash_node(int var_index, BDDNode *low, BDDNode *high, int table_size){
    unsigned int hash = (unsigned int)var_index ^ (unsigned long int)low ^ (unsigned long int)high;
    return hash % table_size;
}

BDDNode *find_node(HashTable *hashTable, int var_index, BDDNode *low, BDDNode *high){
    if(!hashTable){
        return NULL;
    }
    unsigned int index = hash_node(var_index, low, high, hashTable->size);
    HashEntry *entry = hashTable->table[index];
    while(entry != NULL){
        if(entry->var_index == var_index && entry->low == low && entry->high == high){
            return entry->node;
        }
        entry = entry->next;
    }
    return NULL;
}

void add_node(HashTable *hashTable, BDDNode *node){
    if(!hashTable || !node){
        return;
    }
    unsigned int index = hash_node(node->var_index, node->low, node->high, hashTable->size);
    HashEntry *entry = malloc(sizeof(HashEntry));
    entry->var_index = node->var_index;
    entry->low = node->low;
    entry->high = node->high;
    entry->node = node;
    entry->next = hashTable->table[index];
    hashTable->table[index] = entry;
}

void free_hash_table(HashTable *hashTable){
    if(!hashTable) return;
    for(int i = 0; i < hashTable->size; i++){
        HashEntry *entry = hashTable->table[i];
        while(entry != NULL){
            HashEntry *next = entry->next;
            free(entry);
            entry = next;
        }
    }
    free(hashTable->table);
    free(hashTable);
}

bool is_freed(HashTable *freed_nodes, BDDNode *node){
    if(!freed_nodes || !node){
        return false;
    }
    unsigned int index = (unsigned long int)node % freed_nodes->size;
    HashEntry *entry = freed_nodes->table[index];
    while(entry != NULL){
        if(entry->node == node){
            return true;
        }
        entry = entry->next;
    }
    return false;
}

void free_terms(Term *first){
    Term *current = first;
    while(current != NULL){
        Term *next = current->next;
        free(current);
        current = next;
    }
}

bool term_contains(Term *term, char symb, bool negation){
    for(int i = 0; i < term->num_symbols; i++){
        if(term->symbols[i] == symb && term->negations[i] == negation){
            return true;
        }
    }
    return false;
}

Term* parse(char *bfunk){
    if(bfunk == NULL || bfunk[0] == '\0') return NULL;

    Term *first = malloc(sizeof(Term));
    memset(first->symbols, 0, sizeof(first->symbols));
    memset(first->negations, 0, sizeof(first->negations));
    first->num_symbols = 0;
    first->next = NULL;

    Term *current = first;
    int sym_index = 0;

    for(int i = 0; bfunk[i] != '\0'; i++){
        if(bfunk[i] == '+'){
            Term *new_term = malloc(sizeof(Term));
            memset(new_term->symbols, 0, sizeof(new_term->symbols));
            memset(new_term->negations, 0, sizeof(new_term->negations));
            new_term->num_symbols = 0;
            new_term->next = NULL;
            current->next = new_term;
            current = new_term;
            sym_index = 0;
        } 
        else if(bfunk[i] == '!'){
            i++;
            if(bfunk[i] == '\0') continue;
            if(sym_index < 20 && !term_contains(current, bfunk[i], true)){
                current->symbols[sym_index] = bfunk[i];
                current->negations[sym_index] = true;
                current->num_symbols++;
                sym_index++;
            }
        } 
        else if(bfunk[i] >= 'A' && bfunk[i] <= 'Z'){
            if(sym_index < 20 && !term_contains(current, bfunk[i], false)){
                current->symbols[sym_index] = bfunk[i];
                current->negations[sym_index] = false;
                current->num_symbols++;
                sym_index++;
            }
        }
    }
    return first;
}

bool evaluate_term(Term *term, char *order, bool *values){
    for(int i = 0; i < term->num_symbols; i++){
        char symb = term->symbols[i];
        bool negation = term->negations[i];
        int var_index = -1;
        for(int j = 0; order[j] != '\0'; j++){
            if(order[j] == symb){
                var_index = j;
                break;
            }
        }
        if(var_index == -1){
            continue;
        }
        bool var_value = values[var_index];
        if((var_value && negation) || (!var_value && !negation)){
            return false;
        }
    }
    return true;
}

bool evaluate_function(Term *first_term, char *order, bool *values){
    Term *current = first_term;
    while(current != NULL){
        if(evaluate_term(current, order, values)){
            return true;
        }
        current = current->next;
    }
    return false;
}

BDDNode *BDD_build(Term *first_term, char *order, int level, bool *values, int *size, HashTable *hashTable, BDDNode *leaf_0, BDDNode *leaf_1){
    if(level >= strlen(order)){
        bool result = evaluate_function(first_term, order, values);
        return result ? leaf_1 : leaf_0;
    }

    bool *values_low = malloc(strlen(order) * sizeof(bool));
    bool *values_high = malloc(strlen(order) * sizeof(bool));
    memcpy(values_low, values, strlen(order) * sizeof(bool));
    memcpy(values_high, values, strlen(order) * sizeof(bool));

    values_low[level] = false;
    BDDNode *low = BDD_build(first_term, order, level + 1, values_low, size, hashTable, leaf_0, leaf_1);

    values_high[level] = true;
    BDDNode *high = BDD_build(first_term, order, level + 1, values_high, size, hashTable, leaf_0, leaf_1);

    free(values_low);
    free(values_high);

    // redukcia typ I
    if(low == high){
        return low;
    }

    // redukcia typ S
    BDDNode *existing = find_node(hashTable, level, low, high);
    if(existing != NULL){
        return existing;
    }

    BDDNode *node = malloc(sizeof(BDDNode));
    node->var_index = level;    
    node->low = low;
    node->high = high;
    node->value = '\0';
    (*size)++;

    add_node(hashTable, node);

    return node;
}

BDD *BDD_create(char *bfunk, char *order){
    Term *first_term = parse(bfunk);
    if(first_term == NULL){
        return NULL;
    }

    BDD *bdd = malloc(sizeof(BDD));
    bdd->num_vars = strlen(order);
    bdd->size = 0;
    bdd->order = malloc((strlen(order) + 1) * sizeof(char));
    strcpy(bdd->order, order);

    HashTable *hashTable = create_hash_table();
    BDDNode *leaf_0 = malloc(sizeof(BDDNode));
    leaf_0->var_index = -1;
    leaf_0->low = NULL;
    leaf_0->high = NULL;
    leaf_0->value = '0';
    bdd->size++;
    
    BDDNode *leaf_1 = malloc(sizeof(BDDNode));
    leaf_1->var_index = -1;
    leaf_1->low = NULL;
    leaf_1->high = NULL;
    leaf_1->value = '1';
    bdd->size++;

    bool *values = calloc(bdd->num_vars, sizeof(bool));
    bdd->root = BDD_build(first_term, order, 0, values, &bdd->size, hashTable, leaf_0, leaf_1);

    free(values);
    free_terms(first_term);
    free_hash_table(hashTable);

    return bdd;
}
void free_bdd_node(BDDNode *node, HashTable *freed_nodes){
    if(node == NULL || is_freed(freed_nodes, node)) return;
    free_bdd_node(node->low, freed_nodes);
    free_bdd_node(node->high, freed_nodes);
    
    unsigned int index = (unsigned long int)node % freed_nodes->size;
    HashEntry *entry = malloc(sizeof(HashEntry));
    if(entry != NULL){
        entry->var_index = -1;
        entry->low = NULL;
        entry->high = NULL;
        entry->node = node;
        entry->next = freed_nodes->table[index];
        freed_nodes->table[index] = entry;
    }
    
    free(node);
}

void free_bdd(BDD *bdd){
    if(bdd == NULL) return;
    if(bdd->order != NULL){
        free(bdd->order);
    }
    HashTable *hashTable = create_hash_table();
    free_bdd_node(bdd->root, hashTable);
    free_hash_table(hashTable);
    free(bdd);
}

char *extract_variables(char *bfunk){
    if(bfunk == NULL){ 
        return NULL;
    }

    char vars['Z' - 'A' + 2] = {0};
    int var_count = 0;

    for(int i = 0; bfunk[i] != '\0'; i++){
        if(bfunk[i] >= 'A' && bfunk[i] <= 'Z'){
            char var = bfunk[i];
            bool exists = false;
            for(int j = 0; j < var_count; j++){
                if(vars[j] == var){
                    exists = true;
                    break;
                }
            }
            if(!exists && var_count < 26){
                vars[var_count++] = var;
            }
        }
    }
    vars[var_count] = '\0';

    size_t len = strlen(vars) + 1;
    char *result = malloc(len * sizeof(char));
    strcpy(result, vars);
    return result;
}


BDD *BDD_create_with_best_order(char *bfunk){
    char *initial_order = extract_variables(bfunk);
    if(initial_order == NULL || initial_order[0] == '\0'){
        free(initial_order);
        return NULL;
    }

    int N = strlen(initial_order);
    char *current_order = malloc((N + 1) * sizeof(char));
    strcpy(current_order, initial_order);

    BDD *best_bdd = NULL;
    int min_size = -1;
    char *best_order = NULL;

    for(int i = 0; i < N; i++){
        BDD *bdd = BDD_create(bfunk, current_order);

        if(min_size == -1 || bdd->size < min_size){
            if(best_bdd){
                free_bdd(best_bdd);
            }
            free(best_order);
            best_order = malloc((N + 1) * sizeof(char));
            strcpy(best_order, current_order);
            best_bdd = bdd;
            min_size = bdd->size;
            if(best_bdd->order) free(best_bdd->order);
            size_t order_len = strlen(best_order) + 1;
            best_bdd->order = malloc(order_len * sizeof(char));
            strcpy(best_bdd->order, best_order);
        } 
        else{
            free_bdd(bdd);
        }

        char first = current_order[0];
        for(int j = 0; j < N - 1; j++){
            current_order[j] = current_order[j + 1];
        }
        current_order[N - 1] = first;
        current_order[N] = '\0';
    }

    free(current_order);
    free(initial_order);
    free(best_order);
    return best_bdd;
}

char BDD_use(BDD *bdd, char *inputs){
    if(bdd == NULL || strlen(inputs) != bdd->num_vars ){return -1; }

    BDDNode *current = bdd->root;
    while(current && current->var_index != -1){
        char input_value = inputs[current->var_index];
        if(input_value != '0' && input_value != '1'){
            return -1;
        }
        if(input_value == '0'){
            current = current->low;
        } 
        else{
            current = current->high;
        }
    }
    return current->value;
}

void print_bdd_node(BDDNode *node, int level, char *order){
    if(node == NULL){
        for(int i = 0; i < level; i++) printf("  ");
        printf("Leaf: NULL\n");
        return;
    }

    for(int i = 0; i < level; i++){ 
        printf("  ");
    }
    if(node->var_index == -1){
        printf("Leaf: %c\n", node->value);
    } 
    else{
        printf("Node: %c\n", order[node->var_index]);
        for(int i = 0; i < level; i++){ 
            printf("  ");
        }
        printf("  L:\n");
        print_bdd_node(node->low, level + 1, order);

        for(int i = 0; i < level; i++){
            printf("  ");
        }
        printf("  H:\n");
        print_bdd_node(node->high, level + 1, order);
    }
}

void print_bdd(BDD* bdd){
    print_bdd_node(bdd->root, 0, bdd->order);
}
