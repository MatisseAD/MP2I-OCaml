#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

int mot_vide(char *u, int n) {
    if (n == 0) {
        return 1;
    } else {
        return 0;
    }
}

int min(int a, int b) {
    if (a <= b) {
        return a;
    } else {
        return b;
    }
}

int c(char *u, int nu, char *v, int nv) {
    if (mot_vide(u, nu)) {
        return nv;
    } else if (mot_vide(v, nv)) {
        return nu;
    } else if (u[nu - 1] == v[nv - 1]) {
        return c(u, nu - 1, v, nv - 1);
    } else {
        return min(min(c(u, nu - 1, v, nv) + 1, c(u, nu, v, nv - 1) + 1), c(u, nu - 1, v, nv - 1) + 1);
    }
}

int **PD(char *u, int nu, char *v, int nv) {
    int **m = malloc((nu + 1) * sizeof(int *));
    for (int i = 0; i < nu + 1; i++) {
        m[i] = malloc((nv + 1) * sizeof(int));
    }
    for (int i = 0; i < nu + 1; i++) {
        m[i][0] = i;
    }
    for (int j = 0; j < nv + 1; j++) {
        m[0][j] = j;
    }
    for (int i = 1; i < nu; i++) {
        for (int j = 1; j < nv; j++) {
            if (u[i - 1] == v[j - 1]) {
                m[i][j] = m[i - 1][j - 1];
            } else {
                m[i][j] = min(min(m[i - 1][j] + 1, m[i][j - 1] + 1), m[i - 1][j - 1] + 1);
            }
        }
    }


    return m;
}

int main(void) {

    char u[10] = "matusseaz";
    char v[8] = "matisse";

    int ans = c(u, 10, v, 8);

    printf("Nb : %d \n", ans);

    int **m = PD(u, 10, v, 8);
    ans = m[9][7];

    printf("Nb : %d \n", ans);

    free(m);

    return 0;
}