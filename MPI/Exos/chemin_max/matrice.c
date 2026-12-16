#include <stdio.h>
#include <stdlib.h>

int max(int a, int b){
    return a > b ? a : b;
}

void parcours_martrice_opt(int** mat_cout, int* ch_opt, int *c_opt, int n, int p){
    int** mat = malloc (sizeof(int*) * n);
    for(int i = 0; i<n; i++){
        mat[i] = malloc(sizeof(int) * p);
    }
    
    mat[0][0] = mat_cout[0][0];

    for (int j = 1; j<p; j++){
        mat[0][j] = mat[0][j-1] + mat_cout[0][j];
    }

    for (int i = 1; i<n; i++){
        mat[i][0] = mat[i-1][0] + mat_cout[i][0];
    }

    for (int i = 1; i<n; i++){
        for(int j = 1; j<p; j++){
            mat[i][j] = mat_cout[i][j] + max(mat[i-1][j], mat[i][j-1]);
        }
    }

    *c_opt = mat[n-1][p-1];

    int case_ch = n+p-3;
    int i = n-1;
    int j = p-1;
    while(case_ch >= 0){
        if (i == 0){
            ch_opt[case_ch] = 1; // droite: on venait de (0, j-1)
            j--;
        } else if (j == 0){
            ch_opt[case_ch] = 0; // bas: on venait de (i-1, 0)
            i--;
        } else if (mat[i-1][j] >= mat[i][j-1]){
            ch_opt[case_ch] = 0; // bas
            i--;
        } else {
            ch_opt[case_ch] = 1; // droite
            j--;
        }
        case_ch--;
    }

    for(int i = 0; i<n; i++){
        free(mat[i]);
    }
    free(mat);
}

void cout_ligne_opt(int** mat_cout, int *c_opt, int n, int p){
    int* ligne = malloc(sizeof(int)* p);
    ligne[0] = mat_cout[0][0];

    for(int j = 1; j<p; j++){
        ligne[j] = mat_cout[0][j] + ligne[j-1];
    }

    for(int i = 1; i<n; i++){
        ligne[0] = mat_cout[i][0] + ligne[0];
        for(int j = 1; j<p; j++){
            ligne[j] = mat_cout[i][j] + max(ligne[j], ligne[j-1]);
        }
    }

    *c_opt = ligne[p-1];
    free(ligne);
}

int main(void){
    int n = 2;
    int p = 4;
    int ** mat_cout = malloc(sizeof(int*) * n);
    for(int i = 0; i<n; i++) {
        mat_cout[i] = malloc(sizeof(int) * p);
    }

    for(int i = 0; i<n; i++){
        for(int j = 0; j<p; j++){
            int cout = rand() % 10;
            mat_cout[i][j] = cout;
            printf("%d ", cout);
        }
        printf("\n");
    }

    int c_opt = 0;
    int* ch_opt = malloc(sizeof(int) * (n+p-2));

    parcours_martrice_opt(mat_cout, ch_opt, &c_opt, n, p);

    printf("Cout maximal: %d \n", c_opt);
    return 0;
}