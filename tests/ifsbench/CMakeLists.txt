# (C) Copyright 2024- ECMWF.
#
# This software is licensed under the terms of the Apache Licence Version 2.0
# which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
# In applying this licence, ECMWF does not waive the privileges and immunities
# granted to it by virtue of its status as an intergovernmental organisation
# nor does it submit to any jurisdiction.

# Name of the virtual environment
set( VENV_NAME "ifsbench_venv" )
set( VENV_PATH "${CMAKE_CURRENT_BINARY_DIR}/${VENV_NAME}" )

# Create a Python virtual environment in the current binary directory.
ecbuild_info( "Create ifsbench virtual environment ${VENV_NAME}" )

execute_process( COMMAND ${Python3_EXECUTABLE} -m venv --copies ${VENV_PATH} )

# Change the context of the search to only find the venv
set( Python3_FIND_VIRTUALENV ONLY )
set( Python3_EXECUTABLE_CACHE ${Python3_EXECUTABLE} )

# Unset Python3_EXECUTABLE because it is also an input variable
# (see documentation, Artifacts Specification section)
unset( Python3_EXECUTABLE )
# To allow cmake to discover the newly created venv if Python3_ROOT_DIR
# was passed as an argument at build-time
set( Python3_ROOT_DIR "${VENV_PATH}" )

# Find newly created python venv
find_package( Python3 COMPONENTS Interpreter REQUIRED )

set( IFSBENCH_PYTHON ${Python3_EXECUTABLE} )

set( PIP_INSTALL_FLAGS "--disable-pip-version-check")

# Make sure the Python installation has (sufficiently recent) pip
execute_process( COMMAND ${Python3_EXECUTABLE} -m ensurepip -U OUTPUT_QUIET )

if( Python3_VERSION VERSION_EQUAL 3.8 )
    execute_process( COMMAND ${Python3_EXECUTABLE} -m pip --disable-pip-version-check
                     install --upgrade pip OUTPUT_QUIET ERROR_QUIET )
endif()

# Install the ifsbench_ecland package. This will also install all necessary
# Python dependencies.
execute_process(
  COMMAND ${IFSBENCH_PYTHON} -m pip install ${PIP_INSTALL_FLAGS} ${CMAKE_CURRENT_SOURCE_DIR} OUTPUT_QUIET
)

set( LAUNCH_COMMAND ${CMAKE_CURRENT_BINARY_DIR}/ifsbench_run.py )

# Link the main runscript into the binary directory.
execute_process(
  COMMAND ${CMAKE_COMMAND} -E create_symlink "${VENV_PATH}/bin/ifsbench_run.py" "${LAUNCH_COMMAND}"
  COMMAND_ERROR_IS_FATAL ANY
)

file( COPY ${CMAKE_CURRENT_SOURCE_DIR}/arch.yaml DESTINATION ${CMAKE_CURRENT_BINARY_DIR} )
file( COPY ${CMAKE_CURRENT_SOURCE_DIR}/tech.yaml DESTINATION ${CMAKE_CURRENT_BINARY_DIR} )
file( COPY ${CMAKE_CURRENT_SOURCE_DIR}/custom_launchers.yaml DESTINATION ${CMAKE_CURRENT_BINARY_DIR} )
file( COPY ${CMAKE_CURRENT_SOURCE_DIR}/gpu_srun_launcher.yaml DESTINATION ${CMAKE_CURRENT_BINARY_DIR} )
file( COPY ${CMAKE_CURRENT_SOURCE_DIR}/gpu_cuda_gdb_launcher.yaml DESTINATION ${CMAKE_CURRENT_BINARY_DIR} )

## CI tests

set( REFDIR "${CMAKE_CURRENT_SOURCE_DIR}/references" )

foreach( prec sp dp )
  if( HAVE_${prec} )

    string(TOUPPER "${prec}" PREC)

    # Generate precision-specific test.yaml with correct binary path
    set( ECLAND_PREC ${PREC} )
    configure_file( ${CMAKE_CURRENT_SOURCE_DIR}/test_v1_EU.yaml ${CMAKE_CURRENT_BINARY_DIR}/test_v1_EU_${prec}.yaml @ONLY )
    configure_file( ${CMAKE_CURRENT_SOURCE_DIR}/test_2d_gl_t21.yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_t21_${prec}.yaml @ONLY )
    configure_file( ${CMAKE_CURRENT_SOURCE_DIR}/test_2d_gl_tco399.yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_tco399_${prec}.yaml @ONLY )

    # Set tolerances for validation
    if(${prec} MATCHES "sp")
      set( RTOL 1.e-03 )
      set( ATOL 1.e-05 )
    else()
      set( RTOL 5.e-05 )
      set( ATOL 1.e-08 )
    endif()

    # Test the default forcing flux configuration (backward accumulation)
    # with different parallelisation strategies (processes and threads)
    foreach( TEST_NAME
             v1_EU_default
             v1_EU_multiprocess
             v1_EU_multithread
             v1_EU_multiprocess_thread
           )
        ecbuild_add_test( TARGET ecland_ifsbench_${TEST_NAME}_${prec}
            TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
            ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_v1_EU_${prec}.yaml ${TEST_NAME}
                --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_ifsbench_${TEST_NAME}_${prec}
                --validate=${REFDIR}/reference_v1_EU_default_${prec}.yaml
                --absolute-tolerance=${ATOL} --relative-tolerance=${RTOL}
        )
    endforeach()

    # Test centered accumulation of forcing fluxes
    ecbuild_add_test( TARGET ecland_ifsbench_v1_EU_centered_${prec}
        TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
        ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_v1_EU_${prec}.yaml v1_EU_centered
            --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_ifsbench_v1_EU_centered_${prec}
            --validate=${REFDIR}/reference_v1_EU_centered_${prec}.yaml
            --absolute-tolerance=${ATOL} --relative-tolerance=${RTOL}
    )

    # Test forward accumulation of forcing fluxes (currently defunct!)
    ecbuild_add_test( TARGET ecland_ifsbench_v1_EU_forward_${prec}
        TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
        ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_v1_EU_${prec}.yaml v1_EU_forward
            --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_ifsbench_v1_EU_forward_${prec}
    )

    # Disable Forward test variant - currently not supported
    set_property(TEST ecland_ifsbench_v1_EU_forward_${prec} PROPERTY DISABLED TRUE)


    # Test for a global T21 configuration with and without CMF enabled
    ecbuild_add_test( TARGET ecland_ifsbench_2d_gl_t21_cmf_${prec}
        TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
        ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_t21_${prec}.yaml 2d_gl_t21_cmf
            --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_2d_gl_t21_cmf
            --validate=${REFDIR}/reference_2d_gl_t21_cmf_${prec}.yaml --atol=${ATOL} --rtol=${RTOL}
    )
    ecbuild_add_test( TARGET ecland_ifsbench_2d_gl_t21_nocmf_${prec}
        TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
        ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_t21_${prec}.yaml 2d_gl_t21_nocmf
            --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_2d_gl_t21_nocmf
            --validate=${REFDIR}/reference_2d_gl_t21_nocmf_${prec}.yaml --atol=${ATOL} --rtol=${RTOL}
    )

    # Large global tests run only on HPC CI - this is land-only, no CMF (yet).
    ecbuild_add_test( TARGET ecland_ifsbench_2d_gl_tco399_nocmf_${prec}
        TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
        ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_tco399_${prec}.yaml 2d_gl_tco399_nocmf
            --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_ifsbench_2d_gl_tco399_nocmf_${prec}
            --validate=${REFDIR}/reference_2d_gl_tco399_nocmf_${prec}.yaml --atol=${ATOL} --rtol=${RTOL}
   	    --arch=atos -f"--mem=80G"
        LABELS IFSBENCH LARGE
    )

    if( HAVE_ACC AND HAVE_LOKI )
        # Add GPU-specific tests when OpenACC and Loki are enabled

        ecbuild_add_test( TARGET ecland_ifsbench_2d_gl_t21_cmf_gpu_${prec}
            TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
            ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_2d_gl_t21_${prec}.yaml 2d_gl_t21_nocmf
                --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_2d_gl_t21_nocmf_gpu_${prec}
                --validate=${REFDIR}/reference_2d_gl_t21_cmf_${prec}.yaml --atol=${ATOL} --rtol=${RTOL}
                --arch=atos --tech=gpu --launcher-config=${CMAKE_CURRENT_BINARY_DIR}/gpu_srun_launcher.yaml
        )

        ecbuild_add_test( TARGET ecland_ifsbench_v1_EU_forward_gpu_${prec}
            TYPE SCRIPT COMMAND ${LAUNCH_COMMAND}
            ARGS from_yaml ${CMAKE_CURRENT_BINARY_DIR}/test_v1_EU_${prec}.yaml v1_EU_forward
                --run-dir=${CMAKE_CURRENT_BINARY_DIR}/ecland_ifsbench_v1_EU_forward_gpu_${prec}
                --arch=atos --tech=gpu --launcher-config=${CMAKE_CURRENT_BINARY_DIR}/gpu_srun_launcher.yaml
        )
    endif()

  endif()
endforeach()



# Restore cached python interpreter
set(Python3_EXECUTABLE ${Python3_EXECUTABLE_CACHE})
