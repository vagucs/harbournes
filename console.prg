/*
Emulador NES

Convertido do projeto https://github.com/fogleman/nes

Wagner Nunes da Silva
www.vagucs.com.br

vagucs@gmail.com
vagucs@vagucs.com.br
vagucs@bol.com.br

*/
#define XHB_BITOP // Habilita das operações | & ^^

#include "nesopt.ch"
#include "xhb.ch"
#include "common.ch"
#include "hbclass.ch"

// Mudar a versao sempre que NES_CoreState mudar
#define ESTADO_MARCA  "HBNES"
#define ESTADO_VERSAO 1

// Junta cartucho, controles e telas. A emulacao fica em nescore.prg e nescpu.prg
CREATE CLASS Console
   VAR Cartridge   INIT Nil
   VAR Controller1 INIT Nil
   VAR Controller2 INIT Nil
   VAR Frame       INIT 0    // frames emulados
   VAR front                 // imagem pronta
   VAR back                  // imagem sendo desenhada

   METHOD New(path)
   METHOD StepFrame()
   METHOD StepFrameFast()
   METHOD Buffer()
   METHOD SetButtons1(buttons)
   METHOD SetButtons2(buttons)
   METHOD SaveState(cFile)
   METHOD LoadState(cFile)
   METHOD Close()
END CLASS

METHOD New(path) CLASS Console

   ::Cartridge   := LoadNESFile(path)
   if valtype(::Cartridge) != "O"
      // arquivo invalido ou mapper nao suportado
      ::Cartridge := nil
      return Self
   end if
   ::Controller1 := Controller():New()
   ::Controller2 := Controller():New()
   ::front := Image():New(0,0,256,240)
   ::back  := Image():New(0,0,256,240)

   NES_CoreInit( ::Cartridge, ::Controller1, ::Controller2 )

   return Self

// Emula e desenha um frame. Retorna os ciclos de CPU
METHOD StepFrame() CLASS Console
   local cpuCycles, tmp

   cpuCycles := NES_CoreFrame( ::back:Buffer, .t. )
   tmp     := ::front
   ::front := ::back
   ::back  := tmp
   ::Frame++

   return cpuCycles

// Emula um frame sem desenhar
METHOD StepFrameFast() CLASS Console
   local cpuCycles := NES_CoreFrame( ::back:Buffer, .f. )
   ::Frame++
   return cpuCycles

METHOD Buffer() CLASS Console
   return ::front:Buffer

METHOD SetButtons1(buttons) CLASS Console
   ::Controller1:SetButtons(buttons)
   return nil

METHOD SetButtons2(buttons) CLASS Console
   ::Controller2:SetButtons(buttons)
   return nil

// Grava o jogo inteiro. Retorna .T. se conseguiu
METHOD SaveState(cFile) CLASS Console
   return hb_memowrit( cFile, hb_serialize( { ESTADO_MARCA, ESTADO_VERSAO, ::Cartridge:Crc, ::Frame, ;
      { ::Controller1:index, ::Controller1:strobe, ::Controller2:index, ::Controller2:strobe }, ;
      NES_CoreState() } ) )

// Retorna "" ou o motivo de nao ter restaurado; nesse caso o jogo segue como estava
METHOD LoadState(cFile) CLASS Console
   local a

   if ! file( cFile )
      return "Slot vazio"
   end if
   a := hb_deserialize( hb_memoread( cFile ) )
   if valtype( a ) != "A" .or. len( a ) != 6 .or. valtype( a[1] ) != "C" .or. ! ( a[1] == ESTADO_MARCA )
      return "Arquivo invalido"
   end if
   if a[2] != ESTADO_VERSAO
      return "Versao diferente"
   end if
   if a[3] != ::Cartridge:Crc
      return "Salvo de outra ROM"
   end if

   ::Frame := a[4]
   ::Controller1:index  := a[5][1]
   ::Controller1:strobe := a[5][2]
   ::Controller2:index  := a[5][3]
   ::Controller2:strobe := a[5][4]
   NES_CoreRestore( a[6] )

   return ""

// Devolve a memoria das telas
METHOD Close() CLASS Console
   _destroy_bitmap( ::front:Buffer )
   _destroy_bitmap( ::back:Buffer )
   return nil

procedure aAloc(xC,xS)
local aRet
#ifdef OTIMIZADO
   aRet := array( xS )
   aFill( aRet, xC )
#else
   local i
   aRet := {=>}
   for i := 1 to xS
      aRet[i] := xC
   next
#endif
return aRet