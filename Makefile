FC = gfortran
FFLAGS = -02 -Wall -Wextra
TARGET = run/epidemic.exe
SRCS = src/epidemic_mod.f90 src/main.f90
all: $(TARGET)
$(TARGET): $(SRCS)
 $(FC) $(FFLAGS) -Jsrc $(SRCS) -o $(TARGET)
clean:
 rm -f src/*.mod src/*.o $(TARGET)
