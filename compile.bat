taskkill -im nes.exe -f
del cpu.txt
rem OTIMIZADO ativo via nesopt.ch (incluido nos .prg). Para desativar: -uNOTOTIMIZADO
hbmk2 -prgflag=-gc3 -prgflag=-l -cflag=-mwindows nes.prg ines.prg grlib.prg console.prg ^
cartridge.prg controller.prg nescore.prg nescpu.prg nesapu.prg image.prg -lxhb -lhbxpp -lllibg -lalleg -lgtalleg ^
-lpng -lddraw -ldxguid -ldinput -lgdi32 -ldsound -lhbct -lalttf -cflag+=-Wall -cflag+=-O3 -cflag+=-flto ^
-cflag+=-DALLEGRO_STATICLINK -nulrdd 