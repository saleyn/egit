CURDIR		:= $(shell pwd)
BASEDIR		:= $(abspath $(dir $(CURDIR)))
PROJECT		?= git
PROJECT		:= $(strip $(PROJECT))

ERL_CXXFLAGS ?= $(shell erl -noshell -noinput -eval "io:format(\"-I~ts/erts-~ts/include -I~ts\", [code:root_dir(), erlang:system_info(version), code:lib_dir(erl_interface, include)]), halt(0).")
ERL_LDFLAGS  ?= $(shell erl -noshell -noinput -eval "io:format(\"-L~ts\", [code:lib_dir(erl_interface, lib)]), halt(0).")

# make defines CXX (as g++) by default, so only an unset-by-user CXX is replaced.
ifeq ($(origin CXX),default)
  ifneq ($(shell which g++),)
    CXX = g++
  else ifneq ($(shell which clang++),)
    CXX = clang++
  endif
endif

DEBUG     ?= 0
NIF_DEBUG ?= $(DEBUG)
NIF_TRACE := $(if $(NIF_TRACE),-DNIF_DEBUG)
CXX_VSN   ?= $(shell $(CXX) --version | sed -n '1s/^[^0-9]\+\([0-9]\+\)\(.[0-9-]\)\+.*$$/\1/p')

ifeq ($(basename $(CXX)),g++)
  ifeq ($(shell expr $(CXX_VSN) \>= 13),1)
    C20_FEATURES=1
  endif
else ifeq ($(basename $(CXX)),clang++)
  ifeq ($(shell expr $(CXX_VSN) \>= 15),1)
    C20_FEATURES=1
  endif
endif

HAVE_FORMAT ?= $(C20_FEATURES)
HAVE_SRCLOC ?= $(C20_FEATURES)
HAVE_FMTLIB := $(shell pkg-config --cflags fmt)
FMTLIB_ARGS := -DFMT_HEADER_ONLY $(if $(HAVE_FMTLIB),$(HAVE_FMTLIB),-Ifmt/include) -Wno-array-bounds -Wno-stringop-overflow

# The flag variables use := so that the shell commands in them run once per
# make invocation, not once per recipe line (each object file and the link).
CPPFLAGS := $(CPPFLAGS) \
  $(if $(findstring $(HAVE_FORMAT),1),-DHAVE_FORMAT,$(FMTLIB_ARGS)) \
  $(if $(findstring $(HAVE_SRCLOC),1),-DHAVE_SRCLOC) \
  $(shell pkg-config --cflags libgit2)

# System type and C compiler/flags.

ifeq ($(NIF_DEBUG),0)
  OPTIMIZE = -O3 -DNDEBUG
else
  OPTIMIZE = -O0 -g
endif

CXXFLAGS   ?= -finline-functions -Wall -std=c++20

CXXFLAGS   := $(CXXFLAGS) $(OPTIMIZE) -fPIC $(ERL_CXXFLAGS)
LDFLAGS    := $(LDFLAGS) $(ERL_LDFLAGS) -lei $(shell pkg-config --libs libgit2) -shared

UNAME_SYS  := $(shell uname -s)
ifeq ($(UNAME_SYS),Darwin)
  LDFLAGS  += -flat_namespace -undefined suppress
endif

SRC_DIR     = $(CURDIR)
SO_OUTPUT  ?= $(BASEDIR)/priv/$(PROJECT).so

# Objects are built out of the source tree, so that a build leaves c_src
# unchanged: in the application's directory under rebar3's build directory
# (REBAR_BUILD_DIR, set for hooks), or the default profile's when make runs
# on its own.
BUILD_BASE :=  $(if $(REBAR_BUILD_DIR),$(REBAR_BUILD_DIR),$(BASEDIR)/_build/default)
OBJ_DIR    ?= $(BUILD_BASE)/lib/egit/obj

SOURCES    := $(wildcard $(SRC_DIR)/*.cpp)
OBJECTS     = $(patsubst $(SRC_DIR)/%.cpp,$(OBJ_DIR)/%.o,$(SOURCES))

COMPILE_CPP = $(CXX) $(CXXFLAGS) $(CPPFLAGS) $(NIF_TRACE) -c

# Targets

all: $(SO_OUTPUT)

clean:
	@rm -f $(SO_OUTPUT)
	@rm -fr $(OBJ_DIR)

info:
	@echo CXX=$(CXX)
	@echo NIF_TRACE=$(NIF_TRACE)
	@echo NIF_DEBUG=$(NIF_DEBUG)
	@echo COMPILE_CPP=$(COMPILE_CPP)

$(SO_OUTPUT): $(OBJECTS)
	@mkdir -p $(BASEDIR)/priv/
	$(CXX) $(OBJECTS) $(LDFLAGS) -o $(SO_OUTPUT)

$(OBJ_DIR)/%.o: $(SRC_DIR)/%.cpp $(wildcard $(SRC_DIR)/*.hpp)
	@mkdir -p $(@D)
	@if [ -z "$(findstring $(HAVE_FORMAT),1)" ] && [ -z "$(HAVE_FMTLIB)" ]; then \
	  echo "==> Updating fmt submodule"; \
	  git -C $(BASEDIR) -c safe.directory='*' submodule update --init --recursive; \
	fi
	$(COMPILE_CPP) $(OUTPUT_OPTION) $<
