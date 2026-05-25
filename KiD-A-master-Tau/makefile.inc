# Makefile para KiD-A con soporte WDM6 y dependencias explícitas de módulos

MODEL = KiD
EXECUTABLE = KiD_$(CASE)
all: $(EXECUTABLE)

### --- SECCIÓN 1: CONFIGURACIÓN SEGURA --- ###
OBJDIR := obj
EXECDIR := bin
SRC_DIR = src
UM_SRC = $(SRC_DIR)/UM_source
A4_SRC = $(SRC_DIR)/4A_code

FC = gfortran
F90 = $(FC) -cpp
NF_CONFIG ?= nf-config
NETCDF_FFLAGS := $(shell $(NF_CONFIG) --fflags 2>/dev/null)
NETCDF_FLIBS := $(shell $(NF_CONFIG) --flibs 2>/dev/null)

ifeq ($(strip $(NETCDF_FFLAGS)),)
INCDF = -I/usr/include
else
INCDF = $(NETCDF_FFLAGS)
endif

ifeq ($(strip $(NETCDF_FLIBS)),)
LDFLAGS = -L/usr/lib/x86_64-linux-gnu -lnetcdff -lnetcdf
else
LDFLAGS = $(NETCDF_FLIBS)
endif

FFLAGS = -cpp $(INCDF) -I$(OBJDIR) -J$(OBJDIR) -DDEF_NX=1 -DDEF_NZ=120 -DCOMMANDLINE=1 \
         -fallow-argument-mismatch -fimplicit-none -O2

# Archivos objeto base
OBJS_F90 = $(patsubst $(SRC_DIR)/%.f90,$(OBJDIR)/%.o, \
  $(filter-out $(SRC_DIR)/module_mp_wdm6.f90, $(wildcard $(SRC_DIR)/*.f90)))
OBJ_WDM6 = $(OBJDIR)/module_mp_wdm6.o

ifdef DEF_UM
OBJS_UM = $(patsubst $(UM_SRC)/%.f90,$(OBJDIR)/UM_source/%.o,$(wildcard $(UM_SRC)/*.f90))
endif

ifdef DEF_4A
OBJS_4A = $(patsubst $(A4_SRC)/%.f90,$(OBJDIR)/4A_code/%.o,$(wildcard $(A4_SRC)/*.f90))
endif

OBJS = $(OBJ_WDM6) $(OBJS_F90) $(OBJS_UM) $(OBJS_4A)


### --- SECCIÓN 2: DEPENDENCIAS EXPLÍCITAS DE MÓDULOS --- ###
$(OBJDIR)/typeKind.o:
$(OBJDIR)/parameters.o: $(OBJDIR)/typeKind.o
$(OBJDIR)/physconst.o:
$(OBJDIR)/special.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/class_species.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/init_bins.o: $(OBJDIR)/special.o $(OBJDIR)/class_species.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/switches.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/input_variables.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/runtime.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/column_variables.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/class_species.o
$(OBJDIR)/aerosols.o: $(OBJDIR)/physconst.o $(OBJDIR)/class_species.o $(OBJDIR)/column_variables.o
$(OBJDIR)/common_physics.o: $(OBJDIR)/physconst.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/interpolation.o: $(OBJDIR)/runtime.o $(OBJDIR)/physconst.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/input_variables.o
$(OBJDIR)/ultf2d_mod.o: $(OBJDIR)/switches.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/advection_interface.o: $(OBJDIR)/runtime.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/column_variables.o $(OBJDIR)/ultf2d_mod.o
$(OBJDIR)/derived_fields.o: $(OBJDIR)/column_variables.o $(OBJDIR)/interpolation.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/diagnostics.o: $(OBJDIR)/namelists.o $(OBJDIR)/header_data.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/test_cases_2d.o: $(OBJDIR)/diagnostics.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/test_cases.o: $(OBJDIR)/derived_fields.o $(OBJDIR)/column_variables.o $(OBJDIR)/common_physics.o $(OBJDIR)/runtime.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/init_bins.o $(OBJDIR)/aerosols.o
$(OBJDIR)/set_profiles.o: $(OBJDIR)/switches.o $(OBJDIR)/input_variables.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/test_cases.o $(OBJDIR)/test_cases_2d.o
$(OBJDIR)/header_data.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/namelists.o: $(OBJDIR)/switches.o $(OBJDIR)/header_data.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/dataset_wdm6_extract.o: $(OBJDIR)/namelists.o $(OBJDIR)/runtime.o $(OBJDIR)/typeKind.o

# Stepfields
$(OBJDIR)/stepfields.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# Divergence
$(OBJDIR)/divergence.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# Thompson07
$(OBJDIR)/module_mp_thompson07.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/mphys_thompson07.o: $(OBJDIR)/module_mp_thompson07.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# wdm6 - MODIFICACIÓN: Añadir module_model_constants Y module_mp_radar como dependencias
$(OBJDIR)/module_mp_wdm6.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/module_model_constants.o $(OBJDIR)/module_mp_radar.o
$(OBJDIR)/mphys_wdm6.o: $(OBJDIR)/dataset_wdm6_extract.o $(OBJDIR)/module_mp_wdm6.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/module_model_constants.o $(OBJDIR)/module_mp_radar.o

# Thompson09
$(OBJDIR)/module_mp_thompson09.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/mphys_thompson09.o: $(OBJDIR)/module_mp_thompson09.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# Morrison Two-Moment
$(OBJDIR)/module_mp_morr_two_moment.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/mphys_morr_two_moment.o: $(OBJDIR)/module_mp_morr_two_moment.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# TAU-bin (dependencias mínimas por módulos)
$(OBJDIR)/mphys_tau_bin_declare.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/module_bin_init.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/module_mp_tau_bin.o: $(OBJDIR)/module_bin_init.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/mphys_tau_bin.o: $(OBJDIR)/mphys_tau_bin_declare.o $(OBJDIR)/module_mp_tau_bin.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o


# Pressure Update
$(OBJDIR)/pressure_update.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# Radar module - NUEVA DEPENDENCIA
$(OBJDIR)/module_mp_radar.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# mphys_interface depende de todos los microfísicos y pressure_update
$(OBJDIR)/mphys_interface.o: \
    $(OBJDIR)/mphys_thompson07.o \
    $(OBJDIR)/mphys_thompson09.o \
    $(OBJDIR)/mphys_wdm6.o \
    $(OBJDIR)/mphys_morr_two_moment.o \
    $(OBJDIR)/mphys_tau_bin.o \
    $(OBJDIR)/pressure_update.o \
    $(OBJDIR)/parameters.o \
    $(OBJDIR)/typeKind.o

# Main depende de mphys_interface, stepfields, divergence - MODIFICACIÓN: Añadir module_model_constants
$(OBJDIR)/main.o: \
    $(OBJDIR)/advection_interface.o \
    $(OBJDIR)/set_profiles.o \
    $(OBJDIR)/runtime.o \
    $(OBJDIR)/namelists.o \
    $(OBJDIR)/dataset_wdm6_extract.o \
    $(OBJDIR)/parameters.o \
    $(OBJDIR)/typeKind.o \
    $(OBJDIR)/module_model_constants.o \
    $(OBJDIR)/mphys_interface.o \
    $(OBJDIR)/stepfields.o \
    $(OBJDIR)/divergence.o

$(OBJDIR)/KiD.o: $(OBJDIR)/main.o



# Otros módulos con dependencias típicas (ajusta según uses)
$(OBJDIR)/divergence.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/advection_interface.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/pressure_update.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/stepfields.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/switches_bin.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o
$(OBJDIR)/module_bin_init.o: $(OBJDIR)/switches_bin.o $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o

# Módulos WDM6 (asegúrate de que module_mp_wdm6 depende de lo necesario) - MODIFICACIÓN: Añadir module_model_constants Y module_mp_radar
$(OBJDIR)/module_mp_wdm6.o: $(OBJDIR)/parameters.o $(OBJDIR)/typeKind.o $(OBJDIR)/class_species.o $(OBJDIR)/module_model_constants.o $(OBJDIR)/module_mp_radar.o

### --- SECCIÓN 3: REGLAS DE COMPILACIÓN --- ###
$(shell mkdir -p $(OBJDIR) $(EXECDIR))

$(OBJ_WDM6): $(SRC_DIR)/module_mp_wdm6.f90 | $(OBJDIR)
	@echo "[WDM6] Compilando módulo microfísico..."
	$(F90) $(FFLAGS) -c $< -o $@ $(INCDF)

$(OBJDIR)/%.o: $(SRC_DIR)/%.f90 | $(OBJDIR)
	@mkdir -p $(@D)
	@echo "Compilando $<..."
	$(F90) $(FFLAGS) -c $< -o $@ $(INCDF)

$(OBJDIR)/%.o: $(SRC_DIR)/%.f | $(OBJDIR)
	@mkdir -p $(@D)
	@echo "Compilando $<..."
	$(F90) $(FFLAGS) -c $< -o $@ $(INCDF)

$(EXECUTABLE): $(OBJS)
	@echo "$(CASE)" > case.used
	@echo "Enlazando ejecutable con WDM6..."
	$(F90) -o $(EXECDIR)/$@ $(OBJS) $(LDFLAGS)
	@echo "¡Compilación exitosa! Ejecutable: $(EXECDIR)/$@"

### --- SECCIÓN 4: OPCIONES ADICIONALES --- ###
wdm6: FFLAGS += -DWDM6_SCHEME
wdm6: $(EXECUTABLE)

clean:
	@echo "Limpiando proyecto..."
	@rm -rf $(OBJDIR)/*.o $(OBJDIR)/*.mod $(EXECDIR)/* case.used
	@echo "Limpieza completada."

.PHONY: all clean wdm6
