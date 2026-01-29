#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include <math.h>
#include "BDD.c" 

char* generate_random_boolean_function(int num_vars) {
    char *vars = malloc(num_vars + 1);
    for(int i = 0; i < num_vars; i++){
        vars[i] = 'A' + i;
    }
    vars[num_vars] = '\0';

    int num_terms = (rand() % 5) + 1;
    char *function = malloc(num_vars * 20 + 100);
    function[0] = '\0';

    bool used[26] = {false};
    for(int i = 0; i < num_vars; i++){
        used[i] = true;
        if(rand() % 2){
            strcat(function, "!");
        }
        char var_str[2] = {vars[i], '\0'};
        strcat(function, var_str);
    }

    for(int i = 0; i < num_terms; i++){
        strcat(function, "+");
        int term_vars = (rand() % num_vars) + 1;
        bool term_used[26] = {false};
        for (int v = 0; v < term_vars; v++) {
            int var_idx;
            do {
                var_idx = rand() % num_vars;
            } while (term_used[var_idx]);
            term_used[var_idx] = true;

            if (rand() % 2) {
                strcat(function, "!");
            }
            char var_str[2] = {vars[var_idx], '\0'};
            strcat(function, var_str);
        }
    }

    free(vars);
    return function;
}

void generate_combinations(int num_vars, char *combination, int pos, bool *values, Term *terms, char *order, int *index, char **combinations){
    if(pos == num_vars){
        combination[pos] = '\0';
        bool result = evaluate_function(terms, order, values);
        combinations[*index] = malloc(num_vars + 1);
        if(combinations[*index]){
            strcpy(combinations[*index], combination);
        }
        (*index)++;
        return;
    }

    combination[pos] = '0';
    values[pos] = false;
    generate_combinations(num_vars, combination, pos + 1, values, terms, order, index, combinations);

    combination[pos] = '1';
    values[pos] = true;
    generate_combinations(num_vars, combination, pos + 1, values, terms, order, index, combinations);
}

double test_bdd_for_num_vars(int num_vars){
    printf("\nTesting for %d variables:\n", num_vars);

    srand(time(NULL));

    int num_functions = 100;
    double total_reduction_full = 0.0, total_reduction_order = 0.0;
    double time_abc = 0.0, time_optimezed = 0.0;
    int errors = 0;

    for(int index = 0; index < num_functions; index++){
        char *bfunk = generate_random_boolean_function(num_vars);
        clock_t start, end;
        printf("F%d: %s\n", index + 1, bfunk);

        char *alphabetical_order = malloc(num_vars + 1);
        for(int i = 0; i < num_vars; i++){
            alphabetical_order[i] = 'A' + i;
        }
        alphabetical_order[num_vars] = '\0';

        BDD *bdd_abc = BDD_create(bfunk, alphabetical_order);
        BDD *bdd_optimized = BDD_create_with_best_order(bfunk);
        Term *terms = parse(bfunk);

        int total_combinations = pow(2, num_vars);
        char **combinations_abc = malloc(total_combinations * sizeof(char *));
        char **combinations_optimized = malloc(total_combinations * sizeof(char *));
        char *combination = malloc(num_vars + 1);
        bool *values = malloc(num_vars * sizeof(bool));

        int index = 0;
        start = clock();
        generate_combinations(num_vars, combination, 0, values, terms, alphabetical_order, &index, combinations_abc);
        bool correct_abc = true;
        for(int i = 0; i < total_combinations; i++){
            if(!combinations_abc[i]) continue;

            for(int j = 0; j < num_vars; j++){
                values[j] = (combinations_abc[i][j] == '1');
            }
            bool expected = evaluate_function(terms, alphabetical_order, values);

            char result_simple = BDD_use(bdd_abc, combinations_abc[i]);
            if(result_simple == -1 || (result_simple == '1') != expected){
                correct_abc = false;
            }
        }
        end = clock();
        time_abc += ((end - start) * 1000) / CLOCKS_PER_SEC;

        index = 0;
        generate_combinations(num_vars, combination, 0, values, terms, bdd_optimized->order, &index, combinations_optimized);
        bool correct_optimized = true;
        for(int i = 0; i < total_combinations; i++){
            if(!combinations_optimized[i]) continue;

            for(int j = 0; j < num_vars; j++){
                values[j] = (combinations_optimized[i][j] == '1');
            }
            bool expected = evaluate_function(terms, bdd_optimized->order, values);

            char result_optimized = BDD_use(bdd_optimized, combinations_optimized[i]);
            if(result_optimized == -1 || (result_optimized == '1') != expected){
                correct_optimized = false;
            }
        }

        if(!correct_abc || !correct_optimized){
            errors++;
            printf("BDD_create error: %d, BDD_create_with_best_order error: %d\n", 1 - correct_abc, 1 - correct_optimized);
        }

        long long int full_tree_nodes = pow(2, num_vars + 1) - 1;
        total_reduction_full += 100.0 * (full_tree_nodes - bdd_optimized->size) / full_tree_nodes;
        total_reduction_order += 100.0 * (bdd_abc->size - bdd_optimized->size) / bdd_abc->size;

        for(int i = 0; i < total_combinations; i++){
            if(combinations_abc[i]){
                free(combinations_abc[i]);
            }
            if(combinations_optimized[i]){
                free(combinations_optimized[i]);
            }
        }
        free(combinations_abc);
        free(combinations_optimized);
        free(combination);
        free(values);
        free_terms(terms);
        free_bdd(bdd_abc);
        free_bdd(bdd_optimized);
        free(bfunk);
        free(alphabetical_order);
    }

    printf("Time: %.0f\n", time_abc);
    printf("Errors found: %d\n", errors);
    printf("Reduction: %.2f\n", total_reduction_full / num_functions);
    printf("Order reduction: %.2f\n", total_reduction_order / num_functions);
    return total_reduction_order / num_functions;
}

int main(void) {
    double reduction = 0;
    int var_1 = 3, var_2 = 15;
    for (int num_vars = var_1; num_vars <= var_2; num_vars++) {
        reduction += test_bdd_for_num_vars(num_vars);
    }
    printf("Reducrtion optimize mean: %.2f", reduction / (var_2 - var_1));
    return 0;
}