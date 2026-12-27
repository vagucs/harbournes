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

#define SOM_TAXA 44100
#define SOM_ALVO 2200

// teclas da Allegro
#define TECLA_F2  48
#define TECLA_F3  49
#define TECLA_F4  50
#define TECLA_ESC 59
#define TECLA_ENTER 67

#define SLOTS 5

#include "xhb.ch"

static sSlot := 1

procedure main(file)

set date to french
set century on
set decimal to 0

request HB_GT_ALLEG //_DEFAULT
request HB_GT_ALLEG_DEFAULT

//gr_inicia()

video_Mode='WINDOW'

video_HEIGHT=1024
video_WIDTH=768
video_VHEIGHT=video_HEIGHT
video_VWIDTH=video_WIDTH
video_BITS=16

if "WINDOW"$video_Mode
   #ifdef __PLATFORM__WINDOWS
   video_Mode='GDIB'
   #else
   video_Mode='XWIN'
   #endif
end if
if "FULLSCREEN"$video_Mode
   #ifdef __PLATFORM__WINDOWS
   video_Mode='DXAC'
   #else
   video_Mode='XWFS'
   #endif
end if

config_driver(video_Mode)
config_lib(video_BITS,video_HEIGHT,video_WIDTH,video_VHEIGHT,video_VWIDTH)

gr_setmode(40,120)

set color to n/w,gr+/b

// Com um parametro o jogo abre direto. ESC no jogo sempre volta para a lista
if !empty(file)
   load_rom(file)
end if
MenuRoms()

// Lista os .nes do diretorio atual ate escolherem "Sair"
procedure MenuRoms()
local aRoms, aNomes, aItem, nResp, nIni := 1, nAlt, nBase, xW

do while .t.
   aRoms := {}
   for each aItem in directory("*.nes")
      aadd(aRoms, aItem[1])
   next
   asort(aRoms,,,{|x,y| upper(x) < upper(y)})

   aNomes := {}
   for each aItem in aRoms
      aadd(aNomes, padr(aItem, 40))
   next
   if empty(aRoms)
      alert("Nenhum arquivo .nes neste diretorio")
   end if
   aadd(aNomes, padr("<Sobre>", 40))
   aadd(aNomes, padr("<Sair>", 40))

   set color to n/w,gr+/b
   set cursor off
   LimpaTeclado()
   nAlt  := min(len(aNomes), 26)
   nBase := 5 + nAlt
   xW := gr_openwin(3,37,nBase,82,'HBNES - escolha o jogo',,.f.,,)
   ShowNesControls()
   nIni := min(nIni, len(aNomes))
   nResp := achoice(5,39,4+nAlt,79,aNomes,.t.,,nIni)
   set color to w/n
   gr_closewin(xW)

   if nResp > 0
      nIni := nResp
   end if
   do case
      case nResp = 0
         // ESC no menu nao faz nada, para nao fechar sem querer ao sair do jogo
      case nResp <= len(aRoms)
         load_rom(aRoms[nResp])
      case nResp = len(aRoms) + 1
         alert("NES Emulation test;in Harbour.;;By vagucs;;www.vagucs.com.br;;vagucs@bol.com.br")
      otherwise
         quit
   end case
enddo

// Descarta o que foi digitado durante o jogo e espera soltarem ESC e Enter
procedure LimpaTeclado()
   do while AllegKeyDown( TECLA_ESC ) .or. AllegKeyDown( TECLA_ENTER )
      NES_Rest( 10 )
   end do
   NES_KeyClear()
   clear typeahead
return

/*    START_PUB_VAR -> Start public variables    */
procedure start_pub_var
local i

Public CPUFrequency := 1789773

Public frameCounterRate  :=   CPUFrequency / 240.0

Public lengthTable := {10, 254, 20, 2, 40, 4, 80, 6, 160, 8, 60, 10, 14, 12, 26, 14,;
                       12, 16, 24, 18, 48, 20, 96, 22, 192, 24, 72, 26, 16, 28, 32, 30}

Public dutyTable := {{0, 1, 0, 0, 0, 0, 0, 0},;
                     {0, 1, 1, 0, 0, 0, 0, 0},;
                     {0, 1, 1, 1, 1, 0, 0, 0},;
                     {1, 0, 0, 1, 1, 1, 1, 1}}

Public triangleTable := {15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0,;
                         0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15}

Public noiseTable := {4, 8, 16, 32, 64, 96, 128, 160, 202, 254, 380, 508, 762, 1016, 2034, 4068}

Public dmcTable := {214, 190, 170, 160, 143, 127, 113, 107, 95, 80, 71, 64, 53, 42, 36, 27}

Public pulseTable:={}
Public tndTable:={}

for i := 1 to 32
   aadd(pulseTable, 95.52 / (8128.0/i + 100))
next
for i := 1 to 204
   aadd(tndTable, 163.67 / (24329.0/i + 100))
next

Public interruptNone       := 1
Public interruptNMI        := 2
Public interruptIRQ        := 3

Public modeAbsolute        := 1
Public modeAbsoluteX       := 2
Public modeAbsoluteY       := 3
Public modeAccumulator     := 4
Public modeImmediate       := 5
Public modeImplied         := 6
Public modeIndexedIndirect := 7
Public modeIndirect        := 8
Public modeIndirectIndexed := 9
Public modeRelative        := 10
Public modeZeroPage        := 11
Public modeZeroPageX       := 12
Public modeZeroPageY       := 13


Public pLog:=.f.
//                          1              2                  3             4                 5                 6               7                8
Public Palette := {0x666666,0x002A88,0x1412A7,0x3B00A4,0x5C007E,0x6E00040,0x6C0600,0x561D00,; // 8
                   0x333500,0x0B4800,0x005200,0x004F08,0x00404D,0x0000000,0x000000,0x000000,; // 16
                   0xADADAD,0x155FD9,0x4240FF,0x7527FE,0xA01ACC,0xB71E07B,0xB53120,0x994E00,; // 24
                   0x6B6D00,0x388700,0x0C9300,0x008F32,0x007C8D,0x0000000,0x000000,0x000000,; // 32
                   0xFFFEFF,0x64B0FF,0x9290FF,0xC676FF,0xF36AFF,0xFE6E0CC,0xFE8170,0xEA9E22,; // 40
                   0xBCBE00,0x88D800,0x5CE430,0x45E082,0x48CDDE,0x4F4F04F,0x000000,0x000000,; // 48
                   0xFFFEFF,0xC0DFFF,0xD3D2FF,0xE8C8FF,0xFBC2FF,0xFEC40EA,0xFECCC5,0xF7D8A5,; // 56
                   0xE4E594,0xCFEF96,0xBDF4AB,0xB3F3CC,0xB5EBF2,0xB8B80B8,0x000000,0x000000,} // 64

Public PaletteColors := {}

procedure initPaletteColors()
local i, c, r, g, b
   PaletteColors := array( 64 )
   for i := 1 to 64
      c := Palette[i]
      r := int( c / 65536 ) % 256
      g := int( c / 256 ) % 256
      b := c % 256
      PaletteColors[i] := makecol( r, g, b )
   next
return NIL

procedure load_rom(cFilename)
start_pub_var()
initPaletteColors()

//cFilename="nestest.nes"
if !file(cFilename)
   alert("File not found!")
   return
end if

set color to w/n
clear
? "Criando console virtual"
hNes=Console():New(cFilename)
if hNes:Cartridge == nil
   alert("Nao foi possivel abrir "+cFilename)
   clear
   return
end if

clear
ShowEmuStatsPanel()
MostraSlot(cFilename)

set cursor off
uf=0
xCPU=0
lQuit=.f.
lF2=.f.
lF3=.f.
lF4=.f.
nMsg=0
lSom=NES_SoundOpen( SOM_TAXA )
nProx=hb_milliseconds()
nIni=nProx
nFps=0
do while .t.

   //NES_ToggleDebugKey()
   //ShowPadDebug( hNes )

   aInput := ReadNesInput()
   NES_AdjustFrameSkip( aInput )

   // so age quando a tecla desce, e sempre entre dois frames
   lTecla := AllegKeyDown( TECLA_F2 )
   if lTecla .and. ! lF2
      Mensagem( iif( hNes:SaveState( ArqSlot( cFilename ) ), "Jogo salvo", "Erro ao salvar" ) )
      MostraSlot( cFilename )
      nMsg := uf + 120
   end if
   lF2 := lTecla

   lTecla := AllegKeyDown( TECLA_F3 )
   if lTecla .and. ! lF3
      cErro := hNes:LoadState( ArqSlot( cFilename ) )
      Mensagem( iif( empty( cErro ), "Jogo restaurado", cErro ) )
      nMsg := uf + 120
   end if
   lF3 := lTecla

   lTecla := AllegKeyDown( TECLA_F4 )
   if lTecla .and. ! lF4
      sSlot := iif( sSlot == SLOTS, 1, sSlot + 1 )
      MostraSlot( cFilename )
   end if
   lF4 := lTecla

   if nMsg > 0 .and. uf >= nMsg
      Mensagem( "" )
      nMsg := 0
   end if

   for i := 1 to FrameSkipCount()
      if i > 1
         aInput := ReadNesInput()
      end if
      hNes:SetButtons1( aInput[1] )
      hNes:SetButtons2( aInput[2] )
      if aInput[3]
         lQuit := .t.
         exit
      end if
      if i < FrameSkipCount()
         xCPu += hNes:StepFrameFast()
      else
         xCPu += hNes:StepFrame()
      end if
      if lSom .and. i = FrameSkipCount()
         // no modo acelerado so o ultimo frame de cada volta e ouvido
         AjustaSom( NES_SoundPut( NES_ApuBuffer(), NES_ApuCount() ) )
      end if
   next

   if lQuit
      exit
   end if

   // Sem foco o jogo pausa aqui. Desenhar sem foco pode travar a Allegro: a tela
   // espera o timer enquanto o timer, que redesenha o mouse, espera a tela
   do while ! NES_Focus()
      NES_Rest( 20 )
   end do

   NES_Show( hNes:Buffer(), 256 * 3, 240 * 3 )

   uf++
   if uf % 30 = 0
      nFps := 30000 / max( hb_milliseconds() - nIni, 1 )
      nIni := hb_milliseconds()
      @ 2, 97 say "Frame: " + str( hNes:Frame )
      @ 3, 97 say "CPU  : " + str( xCpu / 30 )
      @ 4, 97 say "Skip : " + str( GetFrameSkip() )
      @ 5, 97 say "FPS  : " + str( nFps, 6, 1 )
      xCpu := 0
   end if

   nProx := EsperaFrame( nProx )

enddo
NES_SoundClose()
hNes:Close()
set color to w/n
clear
// a imagem do jogo passa do fim da area de texto
gr_clear_to_color(_get_buffer(), 0)

// Arquivo do slot atual, ao lado da ROM: MARIO.NES -> MARIO.sv1 a MARIO.sv5
function ArqSlot( cRom )
return hb_FNameExtSet( cRom, ".sv" + hb_ntos( sSlot ) )

procedure MostraSlot( cRom )
   local a := directory( ArqSlot( cRom ) )
   @ 7, 97 say "Slot : " + hb_ntos( sSlot ) + " de " + hb_ntos( SLOTS )
   @ 8, 97 say padr( iif( empty( a ), "(vazio)", dtoc( a[1][3] ) + " " + left( a[1][4], 5 ) ), 22 )
return

procedure Mensagem( cTexto )
   @ 10, 97 say padr( cTexto, 22 )
return

// Segura o jogo em 60 quadros por segundo (NTSC: 60,0988).
// nProx e a hora em que o proximo quadro comeca, em milissegundos com fracao
function EsperaFrame( nProx )
   local nFalta
   nProx += 1000 / 60.0988
   nFalta := nProx - hb_milliseconds()
   if nFalta < -100
      // atrasou demais: recomeca daqui em vez de correr para recuperar
      return hb_milliseconds()
   end if
   do while nFalta > 0
      if nFalta > 2
         NES_Rest( 1 )
      end if
      nFalta := nProx - hb_milliseconds()
   end do
return nProx

// O relogio do jogo e o da placa de som nunca batem exatamente. Muda a taxa em ate
// 0,5%, o que nao se ouve, para a fila ficar sempre perto de SOM_ALVO amostras.
procedure AjustaSom( nFila )
   local n := ( SOM_ALVO - nFila ) / SOM_ALVO
   NES_ApuRate( SOM_TAXA * ( 1 + 0.005 * Max( -1, Min( 1, n ) ) ) )
return
