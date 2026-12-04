## HPC Scripts 

Organization:

```
fia_calib
|-- test_log.txt
|   | Information on unit tests (success, desired outputs, etc.)
|
|-- env.def
|   | File used to build the Apptainer container.sif (see next section)
|
|-- data
|   | Training data for the random forest, saved as compressed RDS
|   
|   
|-- scripts
|   | Scripts from the main repo (so far)
|
|-- test_scripts
|   | Shell and R scripts used to run small unit tests
|
|-- test_outputs
|   | out files, error files, and additional outputs from tests
|
|-- README.md
```

## Containerization

To access R packages in the HPC environment, I used Apptainer to build a container. I built the container in a SSH terminal on the HPC with:

```sh
apptainer build container.sif env.def
```
