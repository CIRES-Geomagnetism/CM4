#include <stdio.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <unistd.h>

#include "cm4_c_library.h"
extern void call_cm4_arr(double* UT,double* thet, double* phi, double* alt,
     double* dst, double* f107, bool* pred1, bool* pred2, bool* pred3, bool* pred4, bool* pred5, bool* pred6,
     bool* CORD, int* NHMF1, int* NHMF2, int* NLMF1, int* NLMF2, int* N, char* cof_path, double* bmdl, double* jmdl, int* cerr);


bool check_file_exist(const char* filename) {
    FILE* file = fopen(filename, "r");
    if (file) {
        fclose(file);
        return true;
    }
    return false;

}

int main(int argc, char* argv[]) {

    char inputs_file[80];

    int max_rows = 3000;
    int opt;
    char out_file[80];
    char key[10];

    bool pred1 = true, pred2 = true, pred3  = true, pred4  = true, pred5  = true, pred6 = true;
    bool CORD = false; // True for geodetic; False for geocentric
    int NHMF1 = 13, NHMF2 = 65, NLMF1 = 1, NLMF2 = 14;
    char cof_path[512] = "umdl.CM4";
    double jmdl[3][4];


    Results results;

    const char* cof_env = getenv("CM4_COEFF_PATH");
    if (cof_env != NULL && cof_env[0] != '\0') {
        strncpy(cof_path, cof_env, sizeof(cof_path) - 1);
        cof_path[sizeof(cof_path) - 1] = '\0';
    }



    while ((opt = getopt(argc, argv, "i:f:k:")) != -1) {
        switch (opt) {
            case 'i':
                strncpy(inputs_file, optarg, sizeof(inputs_file) - 1);
                inputs_file[sizeof(inputs_file) - 1] = '\0';
                break;
            case 'f':
                strncpy(out_file, optarg, sizeof(out_file) - 1);
                out_file[sizeof(out_file) - 1] = '\0';
                break;
            case 'k':
                strncpy(key, optarg, sizeof(key)-1);
                key[sizeof(key) - 1] = '\0';
                break;

            default:
                fprintf(stderr, "Usage: %s [-i the path to the inputs file] [-f the path of output files] [-k the field whcih testvalue file based on]\n", argv[0]);
                return 1;
        }
    }

    if (!check_file_exist(inputs_file)) {
        fprintf(stderr, "Error: input file '%s' does not exist.\n", inputs_file);
        return 1;
    }
    
    if (strncmp(key, "core", sizeof(key)) != 0 && strncmp(key, "crust", sizeof(key)) != 0 && strncmp(key, "iono", sizeof(key)) != 0 && strncmp(key, "magneto", sizeof(key)) != 0) {
        fprintf(stderr, "Error: unknown field was assigned to -k '%s'. Use 'crust', 'core', 'iono', or 'magneto'.\n", key);
        return 1;
    }

    // Open the file for reading

    double* lats  = malloc(max_rows*sizeof(double));
    double* lons  = malloc(max_rows*sizeof(double));
    double* uts   = malloc(max_rows*sizeof(double));

    double* alts  = malloc(max_rows*sizeof(double));
    double* dsts  = malloc(max_rows*sizeof(double));
    double* f107s = malloc(max_rows*sizeof(double));
    double* geocLat = malloc(max_rows*sizeof(double));
    double* radAlt = malloc(max_rows*sizeof(double));
    int N;

    N = load_inputs(lats, lons, alts, uts, dsts, f107s, geocLat, radAlt, max_rows, inputs_file);

    if (N <= 0) {
        fprintf(stderr, "Error: no valid rows were read from the input file.\n");
        return 1;
    }

    if (N != 3000){
        printf("Warning: expected 3000 rows, but got %d rows.\n", N);
    }





    double bmdl[3][7][N];
    double B[3][7][N];
    int cerr = 0;

    if (strncmp(key, "crust", sizeof(key)) == 0){
      double* crust_uts = malloc(max_rows*sizeof(double));
      for (int i = 0; i < max_rows; i++) {
        crust_uts[i] = 2000.0;
      }

      call_cm4_arr(crust_uts, geocLat, lons, radAlt, dsts, f107s, &pred1, &pred2,
                   &pred3, &pred4, &pred5, &pred6, &CORD, &NHMF1, &NHMF2,
                   &NLMF1, &NLMF2, &N, cof_path, (double *)bmdl, (double *)jmdl,
                   &cerr);

      free(crust_uts);
    } else{
        call_cm4_arr(uts, geocLat, lons, radAlt, dsts, f107s, &pred1, &pred2,
                   &pred3, &pred4, &pred5, &pred6, &CORD, &NHMF1, &NHMF2,
                   &NLMF1, &NLMF2, &N, cof_path, (double *)bmdl, (double *)jmdl,
                   &cerr);
    }

    fortran_to_c_order((double *)bmdl, (double *)B, 3, 7, N);

    FILE *fpw = fopen(out_file, "w");
    write_header(fpw);
    write_outputs(uts, lats, lons, alts, dsts, f107s, N, B, fpw, key, geocLat,
                  radAlt);
    fclose(fpw);

    // Free allocated memory
    free(lats);
    free(lons);
    free(uts);

    free(alts);
    free(dsts);
    free(f107s);
    free(geocLat);
    free(radAlt);

    return 0;
}