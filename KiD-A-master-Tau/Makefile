#
# Makefile principal para KiD model (limpio, sin preprocess, sin rutas antiguas)
#

TESTING=#Default is off
OBJDIR=./obj
EXECDIR=./bin

ifdef DEF_UM
deps=-v UM_source
endif

ifdef DEF_4A
deps2=-v 4A_code
endif

# --- REGLAS MODERNAS: delega todo a makefile.inc ---

all:
	./mkdepend.py $(deps) $(deps2) -a $(OBJDIR)/
	make -f makefile.inc TESTING=$(TESTING) COMPILER=$(COMPILER) \
		OBJDIR=$(OBJDIR) EXECDIR=$(EXECDIR) all

clean:
	make -f makefile.inc clean

wdm6:
	make -f makefile.inc TESTING=$(TESTING) COMPILER=$(COMPILER) \
		OBJDIR=$(OBJDIR) EXECDIR=$(EXECDIR) wdm6
