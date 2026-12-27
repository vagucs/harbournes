/*
Emulador NES

Convertido do projeto https://github.com/fogleman/nes

Wagner Nunes da Silva
www.vagucs.com.br

vagucs@gmail.com
vagucs@vagucs.com.br
vagucs@bol.com.br

*/
#include "common.ch"
#include "hbclass.ch"

CREATE CLASS Cartridge
	VAR PRG     init "" // PRG-ROM banks
	VAR CHR     init "" // CHR-ROM banks
	VAR SRAM    init "" // Save RAM
	VAR Mapper  init 0   // mapper type
	VAR Mirror  init 0   // mirroring mode
	VAR Battery init 0   // battery present
	VAR ChrRam  init .f. // CHR gravavel (cartucho sem CHR-ROM)
	VAR Crc     init 0   // identifica a ROM nos jogos salvos
	METHOD New(prg, chr , mapper, mirror, battery)
END CLASS

METHOD New(prg, chr , mapper, mirror, battery) CLASS Cartridge
	::SRAM   :=aAloc(0,0x2000) //repl(chr(0),0x2000)
	::PRG    :=prg
	::CHR    :=chr
	::Mapper :=mapper
	::Mirror :=mirror
	::Battery:=battery
Return Self

