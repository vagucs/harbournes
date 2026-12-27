/*
Emulador NES

Convertido do projeto https://github.com/fogleman/nes

Wagner Nunes da Silva
www.vagucs.com.br

vagucs@gmail.com
vagucs@vagucs.com.br
vagucs@bol.com.br

Nucleo: PPU por linha, mapa de memoria e mappers 0, 1, 2, 4, 7, 15 e 23.
A CPU fica em nescpu.prg e o som em nesapu.prg.

Ideias que dao o desempenho (medir antes de mudar):

- A tela e montada por linha, nao por ponto. Cada linha de tile (8 pontos) fica
  pronta em cache como uma string de 8 bytes com o indice da paleta; o fundo e a
  concatenacao de 33 strings.
- A CPU so para em dois momentos por linha: no ponto 257 (copia do scroll) e no
  fim da linha. NMI, IRQ e sprite zero sao entregues nesses momentos.
- Troca de banco copia o banco para dentro de sM (PRG) ou da visao do cache de
  tiles (CHR), assim a leitura nunca passa pelo mapper.

Efeitos feitos no meio da linha visivel nao sao reproduzidos.
*/

#include "nesopt.ch"

memvar PaletteColors

#define DOTS_ATE_SCROLL  257
#define DOTS_POR_LINHA   341
#define DOTS_ATE_NMI     15

#define MIRROR_HORIZONTAL 0
#define MIRROR_VERTICAL   1
#define MIRROR_SINGLE0    2
#define MIRROR_SINGLE1    3

// CPU
static sM                  // 64K vistos pela CPU
static sReg                // registradores, ver nescpu.prg
static sNmi := .f.         // NMI pendente
static sIrq := .f.         // IRQ do mapper pendente
static sDot := 0           // relogio em pontos da PPU, relativo ao frame

// PPU
static sNT                 // 2K de nametable
static sK                  // por posicao da nametable: tile * 32 + paleta
static sNtBase             // inicio de cada uma das 4 nametables em sNT
static sPal, sOAM
static scPal               // paleta ja convertida para PutRowFast
static slPal := .t.        // scPal precisa ser refeita
static sV := 0, sT := 0, sX := 0, sW := 0
static sCtrl := 0, sMask := 0, sStat := 0, sOamAd := 0, sBuf := 0, sLast := 0
static sSpr                // sprites de cada linha: { { indice, linha do sprite }, ... }
static sLine := 241        // o console liga no inicio do vblank
static sOdd := .f.

// CHR: cache de tiles em bancos de 1K. Cada banco ocupa 2048 posicoes:
// tile * 32 + linha * 4 + paleta
static sCHR, slChrRam
static sTile, sTileF       // normal e espelhado, por banco fisico
static sView               // os 8 bancos visiveis, copiados de sTile
static sBank, sBankNew     // banco fisico em cada janela de 1K
static slBank := .t.       // sBankNew mudou

// PRG
static sPRG, sPrgMap       // banco de 8K mapeado em cada janela de 8000 a FFFF
static sMapper, sCart
static sPad1, sPad2

// Mapper 1
static s1Shift, s1Ctrl, s1Prg, s1Chr0, s1Chr1

// Mapper 4
static s4Sel, s4Reg, s4PrgMode, s4ChrMode, s4Reload, s4Count, s4Irq

// Mapper 15
static s15Lock := .f.      // CHR protegida contra escrita

// Mapper 23 (Konami VRC2 e VRC4)
static s23Prg, s23Swap, s23Chr
static s23Latch, s23Count, s23On, s23After, s23Cycle, s23Acc

function NES_CoreInit( oCart, oPad1, oPad2 )

   sCart   := oCart
   sMapper := oCart:Mapper
   sPad1   := oPad1
   sPad2   := oPad2

   // 3 a mais: a CPU le os operandos junto com o opcode
   sM := NES_Zeros( 65536 + 3 )
   sPRG := oCart:PRG
   sPrgMap := { -1, -1, -1, -1 }

   sCHR := oCart:CHR
   slChrRam := oCart:ChrRam
   sTile  := array( Len( sCHR ) * 2 )
   sTileF := array( Len( sCHR ) * 2 )
   sView  := array( 16384 )
   sBank    := { -1, -1, -1, -1, -1, -1, -1, -1 }
   sBankNew := { 0, 1, 2, 3, 4, 5, 6, 7 }
   slBank := .t.

   sNT  := NES_Zeros( 2048 )
   sK   := NES_Zeros( 2048 )
   sPal := NES_Zeros( 32 )
   sOAM := NES_Zeros( 256 )
   slPal := .t.

   sNmi := .f.
   sIrq := .f.
   sDot := 0
   sV := 0
   sT := 0
   sX := 0
   sW := 0
   sCtrl := 0
   sMask := 0
   sStat := 0
   sOamAd := 0
   sBuf := 0
   sLast := 0
   sLine := 241
   sOdd := .f.
   NES_BuildSprites()

   NES_SetMirror( oCart:Mirror )
   NES_MapperInit()
   NES_ApuInit( sM )

   sReg := { 0, 0, 0, 0xFD, sM[ 0xFFFC + 1 ] + sM[ 0xFFFD + 1 ] * 256, 0, 1, 1, 0, 0, 0, 0, .t. }

return nil

function NES_CoreReg()
return sReg

function NES_CoreMem()
return sM

static function NES_Zeros( n )
   local a := array( n )
   aFill( a, 0 )
return a

// Executa um frame. lRender .F. pula o desenho, mas mantem sprite zero e IRQ.
// Retorna os ciclos de CPU executados.
function NES_CoreFrame( nBmp, lRender )

   local M := sM, aReg := sReg
   local y, nIrq, lHit, lOn, nCycles, lApuIrq

   NES_ApuBeginFrame()

   for y := sLine to 261

      nIrq := 0
      lHit := .f.
      lOn  := hb_bitAnd( sMask, 0x18 ) != 0

      if y < 240
         if y == 0
            NES_BuildSprites()
         endif
         lHit := NES_Line( nBmp, y, lOn, lRender )
      elseif y == 241
         sStat := hb_bitOr( sStat, 0x80 )
         // O NMI sai alguns ciclos depois do bit de vblank: jogos que esperam em
         // $2002 com o NMI ligado precisam desse tempo para enxergar o bit
         NES_RunCPU( M, aReg, Int( ( sDot + DOTS_ATE_NMI ) / 3 ), 0 )
         if sCtrl >= 0x80
            sNmi := .t.
         endif
      elseif y == 261
         sStat := 0
      endif

      // pontos 0 a 256
      lApuIrq := NES_ApuTick( sDot )
      sDot += DOTS_ATE_SCROLL
      if sNmi
         sNmi := .f.
         nIrq := 1
      elseif ( sIrq .or. lApuIrq ) .and. aReg[8] == 0
         nIrq := 2
      endif
      NES_RunCPU( M, aReg, Int( sDot / 3 ), nIrq )

      if sMapper == 23
         NES_Mapper23Clock( DOTS_ATE_SCROLL )
      endif

      if lHit
         sStat := hb_bitOr( sStat, 0x40 )
      endif

      lOn := hb_bitAnd( sMask, 0x18 ) != 0
      if lOn
         if y < 240
            NES_IncY()
            sV := hb_bitOr( hb_bitAnd( sV, 0x7BE0 ), hb_bitAnd( sT, 0x041F ) )
         elseif y == 261
            sV := sT
         endif
         // o hardware zera o endereco de OAM ao buscar os sprites da linha
         if y < 240 .or. y == 261
            sOamAd := 0
         endif
         if sMapper == 4 .and. ( y < 240 .or. y == 261 )
            NES_Mapper4Line()
         endif
      endif

      // pontos 257 a 340
      sDot += DOTS_POR_LINHA - DOTS_ATE_SCROLL
      if y == 261 .and. sOdd .and. lOn
         sDot--
      endif
      nIrq := 0
      lApuIrq := NES_ApuTick( sDot )
      if sNmi
         sNmi := .f.
         nIrq := 1
      elseif ( sIrq .or. lApuIrq ) .and. aReg[8] == 0
         nIrq := 2
      endif
      NES_RunCPU( M, aReg, Int( sDot / 3 ), nIrq )

      if sMapper == 23
         NES_Mapper23Clock( DOTS_POR_LINHA - DOTS_ATE_SCROLL )
      endif

   next

   sLine := 0
   sOdd := ! sOdd

   // zera o relogio a cada frame para os contadores ficarem sempre pequenos
   nCycles := Int( sDot / 3 )
   NES_ApuEndFrame( sDot, nCycles * 3 )
   aReg[12] -= nCycles
   sDot -= nCycles * 3

return nCycles

static procedure NES_IncY()
   local n
   if sV < 0x7000
      sV += 0x1000
   else
      sV := hb_bitAnd( sV, 0x0FFF )
      n := hb_bitAnd( sV, 0x03E0 )
      if n == 29 * 32
         sV := hb_bitXor( sV - n, 0x0800 )
      elseif n == 31 * 32
         sV -= n
      else
         sV += 32
      endif
   endif
return

// Desenha a linha y. Retorna .T. se o sprite zero encostou no fundo.
static function NES_Line( nBmp, y, lOn, lRender )

   local c, K := sK, T := sView, aSpr, aOne, cBg, s
   local b, n, j, m, i, nTo, nFrom, nRow, nNt, x, nOam, tile, attr, bg, px, lBehind, lZero
   local lHit := .f.

   aSpr := sSpr[ y + 1 ]

   if ! lRender
      // sem desenho a linha so interessa para o sprite zero
      if ! lOn .or. Len( aSpr ) == 0 .or. aSpr[1][1] != 0 .or. hb_bitAnd( sStat, 0x40 ) != 0
         return .f.
      endif
   endif

   if slBank
      NES_SyncChr()
   endif

   if ! lOn .or. hb_bitAnd( sMask, 0x08 ) == 0
      c := Replicate( Chr( 0 ), 256 )
   else
      c := ""
      b := iif( hb_bitAnd( sCtrl, 0x10 ) != 0, 8192, 0 ) + hb_bitShift( sV, -12 ) * 4 + 1
      x := hb_bitAnd( sV, 31 )
      nNt := hb_bitAnd( hb_bitShift( sV, -10 ), 3 )
      nRow := hb_bitAnd( sV, 0x03E0 )

      n := sNtBase[ nNt + 1 ] + nRow + 1
      nFrom := n + x
      nTo := n + 31
      for j := nFrom to nTo
         if ( s := T[ m := K[j] + b ] ) == nil
            s := NES_ViewTile( m )
         endif
         c += s
      next

      n := sNtBase[ hb_bitXor( nNt, 1 ) + 1 ] + nRow + 1
      nTo := n + x
      for j := n to nTo
         if ( s := T[ m := K[j] + b ] ) == nil
            s := NES_ViewTile( m )
         endif
         c += s
      next

      if sX != 0
         c := SubStr( c, sX + 1 )
      endif
      if hb_bitAnd( sMask, 0x02 ) == 0
         c := Replicate( Chr( 0 ), 8 ) + SubStr( c, 9 )
      endif
   endif

   if lOn .and. hb_bitAnd( sMask, 0x10 ) != 0 .and. Len( aSpr ) > 0

      if Len( aSpr ) > 8
         sStat := hb_bitOr( sStat, 0x20 )
      endif

      // de tras para frente: o de menor indice fica por cima
      cBg := c
      for i := Min( Len( aSpr ), 8 ) to 1 step -1

         aOne := aSpr[i]
         lZero := aOne[1] == 0
         nOam := aOne[1] * 4
         nRow := aOne[2]
         tile := sOAM[ nOam + 2 ]
         attr := sOAM[ nOam + 3 ]
         x    := sOAM[ nOam + 4 ]
         lBehind := hb_bitAnd( attr, 0x20 ) != 0

         if hb_bitAnd( sCtrl, 0x20 ) == 0
            if attr >= 0x80
               nRow := 7 - nRow
            endif
            n := iif( hb_bitAnd( sCtrl, 0x08 ) != 0, 4, 0 )
         else
            if attr >= 0x80
               nRow := 15 - nRow
            endif
            n := hb_bitAnd( tile, 1 ) * 4
            tile := hb_bitAnd( tile, 0xFE )
            if nRow > 7
               tile++
               nRow -= 8
            endif
         endif

         m := sBank[ n + hb_bitShift( tile, -6 ) + 1 ] * 2048 + ;
              hb_bitAnd( tile, 63 ) * 32 + nRow * 4 + hb_bitAnd( attr, 3 ) + 1
         if sTile[m] == nil
            NES_DecodeTile( m )
         endif
         s := iif( hb_bitAnd( attr, 0x40 ) != 0, sTileF[m], sTile[m] )

         nFrom := iif( x < 8 .and. hb_bitAnd( sMask, 0x04 ) == 0, 9 - x, 1 )
         nTo   := Min( 8, 256 - x )
         for j := nFrom to nTo
            px := hb_BPeek( s, j )
            if px != 0
               bg := hb_BPeek( cBg, x + j )
               if bg != 0
                  if lZero .and. x + j < 256
                     lHit := .t.
                  endif
                  hb_BPoke( @c, x + j, iif( lBehind, bg, px + 16 ) )
               else
                  hb_BPoke( @c, x + j, px + 16 )
               endif
            endif
         next
      next
   endif

   if lRender
      if slPal
         NES_BuildPalette()
      endif
      PutRowFast( nBmp, y, c, scPal )
   endif

return lHit

static procedure NES_BuildPalette()
   local i, c := ""
   for i := 0 to 31
      c += L2Bin( PaletteColors[ sPal[ iif( hb_bitAnd( i, 3 ) == 0, 0, i ) + 1 ] + 1 ] )
   next
   scPal := c
   slPal := .f.
return

// Distribui os 64 sprites pelas linhas em que aparecem
static procedure NES_BuildSprites()
   local i, y, r, nH := iif( hb_bitAnd( sCtrl, 0x20 ) != 0, 15, 7 )
   sSpr := array( 240 )
   for i := 1 to 240
      sSpr[i] := {}
   next
   for i := 0 to 63
      y := sOAM[ i * 4 + 1 ] + 2 // o sprite aparece uma linha depois de Y
      if y <= 240
         for r := 0 to Min( nH, 240 - y )
            AAdd( sSpr[ y + r ], { i, r } )
         next
      endif
   next
return

// ---------------------------------------------------------------- CHR e tiles

// Monta as strings do tile na posicao m do cache (base 1)
static procedure NES_DecodeTile( m )
   local nPal, nAd, lo, hi, j, v, s := "", f := ""
   m--
   nPal := hb_bitAnd( m, 3 ) * 4
   // m = banco * 2048 + tile * 32 + linha * 4 + paleta
   nAd := hb_bitShift( m, -5 ) * 16 + hb_bitAnd( hb_bitShift( m, -2 ), 7 )
   lo := sCHR[ nAd + 1 ]
   hi := sCHR[ nAd + 9 ]
   for j := 7 to 0 step -1
      v := hb_bitAnd( hb_bitShift( lo, -j ), 1 ) + hb_bitAnd( hb_bitShift( hi, -j ), 1 ) * 2
      if v != 0
         v += nPal
      endif
      s += Chr( v )
      f := Chr( v ) + f
   next
   sTile[ m + 1 ] := s
   sTileF[ m + 1 ] := f
return

static function NES_ViewTile( m )
   local n := sBank[ hb_bitShift( m - 1, -11 ) + 1 ] * 2048 + hb_bitAnd( m - 1, 2047 ) + 1
   if sTile[n] == nil
      NES_DecodeTile( n )
   endif
return sView[m] := sTile[n]

// Leva para sView os bancos que mudaram desde a ultima linha
static procedure NES_SyncChr()
   local i
   for i := 1 to 8
      if sBank[i] != sBankNew[i]
         sBank[i] := sBankNew[i]
         ACopy( sTile, sView, sBank[i] * 2048 + 1, 2048, ( i - 1 ) * 2048 + 1 )
      endif
   next
   slBank := .f.
return

static procedure NES_ChrWrite( nAd, value )
   local nBank := sBankNew[ hb_bitShift( nAd, -10 ) + 1 ]
   local nPos, m, i, j
   if ! slChrRam .or. s15Lock
      return
   endif
   nPos := nBank * 1024 + hb_bitAnd( nAd, 1023 )
   if sCHR[ nPos + 1 ] == value
      return
   endif
   sCHR[ nPos + 1 ] := value
   m := hb_bitShift( hb_bitAnd( nAd, 1023 ), -4 ) * 32 + hb_bitAnd( nAd, 7 ) * 4 + 1
   if sTile[ nBank * 2048 + m ] == nil .and. sTile[ nBank * 2048 + m + 1 ] == nil .and. ;
      sTile[ nBank * 2048 + m + 2 ] == nil .and. sTile[ nBank * 2048 + m + 3 ] == nil
      return
   endif
   for j := 0 to 3
      sTile[ nBank * 2048 + m + j ] := nil
   next
   for i := 1 to 8
      if sBank[i] == nBank
         for j := 0 to 3
            sView[ ( i - 1 ) * 2048 + m + j ] := nil
         next
      endif
   next
return

static function NES_ChrRead( nAd )
return sCHR[ sBankNew[ hb_bitShift( nAd, -10 ) + 1 ] * 1024 + hb_bitAnd( nAd, 1023 ) + 1 ]

// ------------------------------------------------------------ E/S vista pela CPU

static function NES_NtPos( v )
return sNtBase[ hb_bitAnd( hb_bitShift( v, -10 ), 3 ) + 1 ] + hb_bitAnd( v, 1023 ) + 1

static function NES_PalPos( v )
   v := hb_bitAnd( v, 31 )
return iif( v >= 16 .and. hb_bitAnd( v, 3 ) == 0, v - 16, v ) + 1

function NES_ReadIO( nAd )
   local r, v

   if nAd < 0x2000
      return sM[ hb_bitAnd( nAd, 0x07FF ) + 1 ]
   elseif nAd < 0x4000
      switch hb_bitAnd( nAd, 7 )
      case 2
         r := hb_bitOr( sStat, hb_bitAnd( sLast, 0x1F ) )
         sStat := hb_bitAnd( sStat, 0x7F )
         sW := 0
         return r
      case 4
         return sOAM[ sOamAd + 1 ]
      case 7
         v := hb_bitAnd( sV, 0x3FFF )
         r := sBuf
         if v < 0x2000
            sBuf := NES_ChrRead( v )
         else
            sBuf := sNT[ NES_NtPos( v ) ]
            if v >= 0x3F00
               r := sPal[ NES_PalPos( v ) ]
            endif
         endif
         sV := hb_bitAnd( sV + iif( hb_bitAnd( sCtrl, 4 ) != 0, 32, 1 ), 0x7FFF )
         return r
      endswitch
      return 0
   elseif nAd >= 0x6000
      return sM[ nAd + 1 ]
   elseif nAd == 0x4015
      return NES_ApuRead( sDot )
   elseif nAd == 0x4016
      return sPad1:Read()
   elseif nAd == 0x4017
      return sPad2:Read()
   endif

return 0

// Retorna os ciclos em que a CPU fica parada
function NES_WriteIO( nAd, value )
   local i, n

   if nAd >= 0x8000
      NES_MapperWrite( nAd, value )
   elseif nAd >= 0x6000
      sM[ nAd + 1 ] := value
   elseif nAd < 0x2000
      sM[ hb_bitAnd( nAd, 0x07FF ) + 1 ] := value
   elseif nAd < 0x4000
      NES_PpuWrite( hb_bitAnd( nAd, 7 ), value )
   elseif nAd == 0x4014
      n := value * 256
      for i := 0 to 255
         sOAM[ hb_bitAnd( sOamAd + i, 255 ) + 1 ] := ;
            iif( value < 0x20, sM[ hb_bitAnd( n + i, 0x07FF ) + 1 ], sM[ n + i + 1 ] )
      next
      return 513
   elseif nAd == 0x4016
      sPad1:Write( value )
      sPad2:Write( value )
   elseif nAd <= 0x4017
      NES_ApuWrite( nAd, value, sDot )
   endif

return 0

static procedure NES_PpuWrite( nReg, value )
   local nAd, k, q, i, cx, cy

   sLast := value

   switch nReg
   case 0
      // ligar o NMI com o vblank ja ativo dispara na hora
      if value >= 0x80 .and. sCtrl < 0x80 .and. sStat >= 0x80
         sNmi := .t.
      endif
      sCtrl := value
      sT := hb_bitOr( hb_bitAnd( sT, 0x73FF ), hb_bitAnd( value, 3 ) * 1024 )
      exit
   case 1
      sMask := value
      exit
   case 3
      sOamAd := value
      exit
   case 4
      sOAM[ sOamAd + 1 ] := value
      sOamAd := hb_bitAnd( sOamAd + 1, 255 )
      exit
   case 5
      if sW == 0
         sT := hb_bitOr( hb_bitAnd( sT, 0x7FE0 ), hb_bitShift( value, -3 ) )
         sX := hb_bitAnd( value, 7 )
         sW := 1
      else
         sT := hb_bitOr( hb_bitAnd( sT, 0x0C1F ), ;
               hb_bitAnd( value, 7 ) * 4096 + hb_bitAnd( value, 0xF8 ) * 4 )
         sW := 0
      endif
      exit
   case 6
      if sW == 0
         sT := hb_bitAnd( sT, 0x00FF ) + hb_bitAnd( value, 0x3F ) * 256
         sW := 1
      else
         sT := hb_bitAnd( sT, 0x7F00 ) + value
         sV := sT
         sW := 0
      endif
      exit
   case 7
      nAd := hb_bitAnd( sV, 0x3FFF )
      if nAd < 0x2000
         NES_ChrWrite( nAd, value )
      elseif nAd < 0x3F00
         k := NES_NtPos( nAd )
         sNT[k] := value
         q := hb_bitAnd( k - 1, 1023 )
         if q < 960
            sK[k] := value * 32 + hb_bitAnd( sK[k], 3 )
         else
            // atributo: repassa a paleta para os 4x4 tiles
            q -= 960
            k := iif( k > 1024, 1024, 0 )
            cx := hb_bitAnd( q, 7 ) * 4
            cy := hb_bitShift( q, -3 ) * 4
            for i := 0 to 15
               nAd := cy + hb_bitShift( i, -2 )
               if nAd < 30
                  nAd := k + nAd * 32 + cx + hb_bitAnd( i, 3 ) + 1
                  sK[nAd] := hb_bitAnd( sK[nAd], 0x1FE0 ) + ;
                     hb_bitAnd( hb_bitShift( value, -( hb_bitAnd( i, 2 ) + iif( i >= 8, 4, 0 ) ) ), 3 )
               endif
            next
         endif
      else
         sPal[ NES_PalPos( nAd ) ] := hb_bitAnd( value, 63 )
         slPal := .t.
      endif
      sV := hb_bitAnd( sV + iif( hb_bitAnd( sCtrl, 4 ) != 0, 32, 1 ), 0x7FFF )
      exit
   endswitch

return

// ------------------------------------------------------------------- Mappers

static procedure NES_SetMirror( nMode )
   switch nMode
   case MIRROR_HORIZONTAL
      sNtBase := { 0, 0, 1024, 1024 }
      exit
   case MIRROR_VERTICAL
      sNtBase := { 0, 1024, 0, 1024 }
      exit
   case MIRROR_SINGLE0
      sNtBase := { 0, 0, 0, 0 }
      exit
   case MIRROR_SINGLE1
      sNtBase := { 1024, 1024, 1024, 1024 }
      exit
   endswitch
return

// Mapeia o banco de 8K nBank na janela nSlot (0 = 8000 ... 3 = E000)
static procedure NES_Prg8( nSlot, nBank )
   nBank := NES_Wrap( nBank, Len( sPRG ) / 8192 )
   if sPrgMap[ nSlot + 1 ] != nBank
      sPrgMap[ nSlot + 1 ] := nBank
      ACopy( sPRG, sM, nBank * 8192 + 1, 8192, 0x8000 + nSlot * 8192 + 1 )
   endif
return

static procedure NES_Prg16( nSlot, nBank )
   nBank := NES_Wrap( nBank, Len( sPRG ) / 16384 )
   NES_Prg8( nSlot * 2, nBank * 2 )
   NES_Prg8( nSlot * 2 + 1, nBank * 2 + 1 )
return

// Mapeia o banco de 1K nBank na janela nSlot (0 a 7)
static procedure NES_Chr1( nSlot, nBank )
   nBank := NES_Wrap( nBank, Len( sCHR ) / 1024 )
   if sBankNew[ nSlot + 1 ] != nBank
      sBankNew[ nSlot + 1 ] := nBank
      slBank := .t.
   endif
return

static procedure NES_Chr4( nSlot, nBank )
   local i
   nBank := NES_Wrap( nBank, Len( sCHR ) / 4096 )
   for i := 0 to 3
      NES_Chr1( nSlot * 4 + i, nBank * 4 + i )
   next
return

// Numero de banco sempre inteiro e dentro da ROM; negativo conta do fim
static function NES_Wrap( nBank, nCount )
   nBank := Int( nBank % nCount )
return iif( nBank < 0, Int( nBank + nCount ), nBank )

static procedure NES_MapperInit()
   local i

   for i := 0 to 7
      NES_Chr1( i, i )
   next

   NES_Prg16( 0, 0 )
   NES_Prg16( 1, -1 )
   s15Lock := .f.

   switch sMapper
   case 1
      s1Shift := 0x10
      s1Ctrl  := 0x0C
      s1Prg   := 0
      s1Chr0  := 0
      s1Chr1  := 0
      exit
   case 4
      s4Sel := 0
      s4Reg := { 0, 0, 0, 0, 0, 0, 0, 0 }
      s4PrgMode := 0
      s4ChrMode := 0
      s4Reload := 0
      s4Count := 0
      s4Irq := .f.
      NES_Prg8( 1, 1 )
      exit
   case 7
      NES_Prg16( 1, 1 )
      exit
   case 15
      // no reset os 32K iniciais ficam visiveis
      NES_Prg16( 1, 1 )
      exit
   case 23
      s23Prg := { 0, 1 }
      s23Swap := .f.
      s23Chr := { 0, 0, 0, 0, 0, 0, 0, 0 }
      s23Latch := 0
      s23Count := 0
      s23On := .f.
      s23After := .f.
      s23Cycle := .f.
      s23Acc := 0
      exit
   endswitch

return

static procedure NES_MapperWrite( nAd, value )

   switch sMapper
   case 1
      NES_Mapper1Write( nAd, value )
      exit
   case 2
      NES_Prg16( 0, value )
      exit
   case 4
      NES_Mapper4Write( nAd, value )
      exit
   case 7
      NES_Prg16( 0, hb_bitAnd( value, 7 ) * 2 )
      NES_Prg16( 1, hb_bitAnd( value, 7 ) * 2 + 1 )
      NES_SetMirror( iif( hb_bitAnd( value, 0x10 ) != 0, MIRROR_SINGLE1, MIRROR_SINGLE0 ) )
      exit
   case 15
      NES_Mapper15Write( nAd, value )
      exit
   case 23
      NES_Mapper23Write( nAd, value )
      exit
   endswitch

return

static procedure NES_Mapper1Write( nAd, value )
   local lFull

   if value >= 0x80
      s1Shift := 0x10
      s1Ctrl  := hb_bitOr( s1Ctrl, 0x0C )
      NES_Mapper1Map()
      return
   endif

   lFull := hb_bitAnd( s1Shift, 1 ) == 1
   s1Shift := hb_bitOr( hb_bitShift( s1Shift, -1 ), hb_bitAnd( value, 1 ) * 16 )
   if ! lFull
      return
   endif

   if nAd < 0xA000
      s1Ctrl := s1Shift
      NES_SetMirror( { MIRROR_SINGLE0, MIRROR_SINGLE1, MIRROR_VERTICAL, MIRROR_HORIZONTAL }[ hb_bitAnd( s1Ctrl, 3 ) + 1 ] )
   elseif nAd < 0xC000
      s1Chr0 := s1Shift
   elseif nAd < 0xE000
      s1Chr1 := s1Shift
   else
      s1Prg := hb_bitAnd( s1Shift, 0x0F )
   endif
   s1Shift := 0x10
   NES_Mapper1Map()

return

static procedure NES_Mapper1Map()

   switch hb_bitAnd( hb_bitShift( s1Ctrl, -2 ), 3 )
   case 0
   case 1
      NES_Prg16( 0, hb_bitAnd( s1Prg, 0xFE ) )
      NES_Prg16( 1, hb_bitOr( s1Prg, 1 ) )
      exit
   case 2
      NES_Prg16( 0, 0 )
      NES_Prg16( 1, s1Prg )
      exit
   case 3
      NES_Prg16( 0, s1Prg )
      NES_Prg16( 1, -1 )
      exit
   endswitch

   if hb_bitAnd( s1Ctrl, 0x10 ) == 0
      NES_Chr4( 0, hb_bitAnd( s1Chr0, 0xFE ) )
      NES_Chr4( 1, hb_bitOr( s1Chr0, 1 ) )
   else
      NES_Chr4( 0, s1Chr0 )
      NES_Chr4( 1, s1Chr1 )
   endif

return

static procedure NES_Mapper4Write( nAd, value )
   local lOdd := hb_bitAnd( nAd, 1 ) == 1

   if nAd < 0xA000
      if lOdd
         s4Reg[ s4Sel + 1 ] := value
      else
         s4PrgMode := hb_bitAnd( hb_bitShift( value, -6 ), 1 )
         s4ChrMode := hb_bitAnd( hb_bitShift( value, -7 ), 1 )
         s4Sel := hb_bitAnd( value, 7 )
      endif
      NES_Mapper4Map()
   elseif nAd < 0xC000
      if ! lOdd
         NES_SetMirror( iif( hb_bitAnd( value, 1 ) == 0, MIRROR_VERTICAL, MIRROR_HORIZONTAL ) )
      endif
   elseif nAd < 0xE000
      if lOdd
         s4Count := 0
      else
         s4Reload := value
      endif
   else
      s4Irq := lOdd
      if ! lOdd
         sIrq := .f.
      endif
   endif

return

static procedure NES_Mapper4Map()
   local n := s4ChrMode * 4, i

   NES_Prg8( iif( s4PrgMode == 0, 0, 2 ), s4Reg[7] )
   NES_Prg8( 1, s4Reg[8] )
   NES_Prg8( iif( s4PrgMode == 0, 2, 0 ), -2 )
   NES_Prg8( 3, -1 )

   NES_Chr1( hb_bitXor( 0, n ), hb_bitAnd( s4Reg[1], 0xFE ) )
   NES_Chr1( hb_bitXor( 1, n ), hb_bitOr( s4Reg[1], 1 ) )
   NES_Chr1( hb_bitXor( 2, n ), hb_bitAnd( s4Reg[2], 0xFE ) )
   NES_Chr1( hb_bitXor( 3, n ), hb_bitOr( s4Reg[2], 1 ) )
   for i := 4 to 7
      NES_Chr1( hb_bitXor( i, n ), s4Reg[ i - 1 ] )
   next

return

// Contador de linhas do mapper 4
static procedure NES_Mapper4Line()
   if s4Count == 0
      s4Count := s4Reload
   else
      s4Count--
      if s4Count == 0 .and. s4Irq
         sIrq := .t.
      endif
   endif
return

// Cartuchos "100 em 1": os dois bits baixos do endereco escolhem o modo
static procedure NES_Mapper15Write( nAd, value )
   local nMode := hb_bitAnd( nAd, 3 ), n := hb_bitAnd( value, 0x3F ), i

   switch nMode
   case 0      // 32K
      NES_Prg16( 0, n )
      NES_Prg16( 1, hb_bitOr( n, 1 ) )
      exit
   case 1      // 16K + ultimo banco do grupo de 128K
      NES_Prg16( 0, n )
      NES_Prg16( 1, hb_bitOr( n, 7 ) )
      exit
   case 2      // o mesmo banco de 8K nas quatro janelas
      for i := 0 to 3
         NES_Prg8( i, n * 2 + iif( value >= 0x80, 1, 0 ) )
      next
      exit
   case 3      // 16K repetido
      NES_Prg16( 0, n )
      NES_Prg16( 1, n )
      exit
   endswitch

   s15Lock := nMode == 0 .or. nMode == 3
   NES_SetMirror( iif( hb_bitAnd( value, 0x40 ) != 0, MIRROR_HORIZONTAL, MIRROR_VERTICAL ) )

return

// O mapper 23 reune placas que ligam as linhas A0/A1 ou A2/A3 da CPU ao chip.
// Nenhum jogo usa as duas, entao basta juntar os dois pares.
static procedure NES_Mapper23Write( nAd, value )
   local nReg := hb_bitAnd( hb_bitOr( nAd, hb_bitShift( nAd, -2 ) ), 3 )
   local n

   switch hb_bitAnd( nAd, 0xF000 )
   case 0x8000
      s23Prg[1] := hb_bitAnd( value, 0x1F )
      NES_Mapper23Prg()
      exit
   case 0x9000
      if nReg >= 2
         s23Swap := hb_bitAnd( value, 2 ) != 0
         NES_Mapper23Prg()
      else
         // jogos de VRC2 so tem o bit 0 e podem escrever FF
         n := hb_bitAnd( value, iif( value == 0xFF, 1, 3 ) )
         NES_SetMirror( { MIRROR_VERTICAL, MIRROR_HORIZONTAL, MIRROR_SINGLE0, MIRROR_SINGLE1 }[ n + 1 ] )
      endif
      exit
   case 0xA000
      s23Prg[2] := hb_bitAnd( value, 0x1F )
      NES_Mapper23Prg()
      exit
   case 0xF000
      switch nReg
      case 0
         s23Latch := hb_bitAnd( s23Latch, 0xF0 ) + hb_bitAnd( value, 0x0F )
         exit
      case 1
         s23Latch := hb_bitAnd( s23Latch, 0x0F ) + hb_bitAnd( value, 0x0F ) * 16
         exit
      case 2
         s23After := hb_bitAnd( value, 1 ) != 0
         s23On    := hb_bitAnd( value, 2 ) != 0
         s23Cycle := hb_bitAnd( value, 4 ) != 0
         if s23On
            s23Count := s23Latch
            s23Acc := 0
         endif
         sIrq := .f.
         exit
      case 3
         s23On := s23After
         sIrq := .f.
         exit
      endswitch
      exit
   otherwise
      // B000 a E003: bancos de CHR de 1K, metade do numero em cada escrita
      n := ( hb_bitShift( nAd, -12 ) - 11 ) * 2 + hb_bitShift( nReg, -1 ) + 1
      if hb_bitAnd( nReg, 1 ) == 0
         s23Chr[n] := hb_bitAnd( s23Chr[n], 0x1F0 ) + hb_bitAnd( value, 0x0F )
      else
         s23Chr[n] := hb_bitAnd( s23Chr[n], 0x0F ) + hb_bitAnd( value, 0x1F ) * 16
      endif
      NES_Chr1( n - 1, s23Chr[n] )
   endswitch

return

static procedure NES_Mapper23Prg()
   NES_Prg8( iif( s23Swap, 2, 0 ), s23Prg[1] )
   NES_Prg8( 1, s23Prg[2] )
   NES_Prg8( iif( s23Swap, 0, 2 ), -2 )
   NES_Prg8( 3, -1 )
return

// Contador do VRC4: conta linhas (341 pontos) ou ciclos de CPU (3 pontos)
static procedure NES_Mapper23Clock( nDots )
   local n, nDiv

   if ! s23On
      return
   endif
   nDiv := iif( s23Cycle, 3, 341 )
   s23Acc += nDots
   n := Int( s23Acc / nDiv )
   s23Acc -= n * nDiv
   do while n > 0
      if s23Count + n <= 255
         s23Count += n
         n := 0
      else
         n -= 256 - s23Count
         s23Count := s23Latch
         sIrq := .t.
      endif
   enddo
return

// ---------------------------------------------------------- Estado do console

// Tudo o que muda durante o jogo. Chamar so entre dois frames.
// Ao mudar esta lista, mudar NES_CoreRestore e a versao em console.prg
function NES_CoreState()
   local aRam := array( 2048 ), aWork := array( 8192 )

   ACopy( sM, aRam, 1, 2048 )
   ACopy( sM, aWork, 0x6000 + 1, 8192 )

return { sReg, aRam, aWork, sPrgMap, sBankNew, iif( slChrRam, sCHR, nil ), ;
         sNT, sK, sNtBase, sPal, sOAM, ;
         { sNmi, sIrq, sDot, sV, sT, sX, sW, sCtrl, sMask, sStat, sOamAd, sBuf, sLast, sLine, sOdd }, ;
         { s1Shift, s1Ctrl, s1Prg, s1Chr0, s1Chr1 }, ;
         { s4Sel, s4Reg, s4PrgMode, s4ChrMode, s4Reload, s4Count, s4Irq }, ;
         s15Lock, ;
         { s23Prg, s23Swap, s23Chr, s23Latch, s23Count, s23On, s23After, s23Cycle, s23Acc }, ;
         NES_ApuState() }

// Volta a um estado de NES_CoreState, do mesmo cartucho
function NES_CoreRestore( aSt )
   local a, i

   sReg := aSt[1]
   ACopy( aSt[2], sM, 1, 2048, 1 )
   ACopy( aSt[3], sM, 1, 8192, 0x6000 + 1 )

   sPrgMap := { -1, -1, -1, -1 }
   for i := 0 to 3
      NES_Prg8( i, aSt[4][ i + 1 ] )
   next

   sBankNew := aSt[5]
   sBank := { -1, -1, -1, -1, -1, -1, -1, -1 }
   slBank := .t.
   if slChrRam
      ACopy( aSt[6], sCHR )
      aFill( sTile, nil )
      aFill( sTileF, nil )
   endif

   sNT     := aSt[7]
   sK      := aSt[8]
   sNtBase := aSt[9]
   sPal    := aSt[10]
   sOAM    := aSt[11]
   slPal   := .t.

   a := aSt[12]
   sNmi   := a[1]
   sIrq   := a[2]
   sDot   := a[3]
   sV     := a[4]
   sT     := a[5]
   sX     := a[6]
   sW     := a[7]
   sCtrl  := a[8]
   sMask  := a[9]
   sStat  := a[10]
   sOamAd := a[11]
   sBuf   := a[12]
   sLast  := a[13]
   sLine  := a[14]
   sOdd   := a[15]

   a := aSt[13]
   s1Shift := a[1]
   s1Ctrl  := a[2]
   s1Prg   := a[3]
   s1Chr0  := a[4]
   s1Chr1  := a[5]

   a := aSt[14]
   s4Sel     := a[1]
   s4Reg     := a[2]
   s4PrgMode := a[3]
   s4ChrMode := a[4]
   s4Reload  := a[5]
   s4Count   := a[6]
   s4Irq     := a[7]

   s15Lock := aSt[15]

   a := aSt[16]
   s23Prg   := a[1]
   s23Swap  := a[2]
   s23Chr   := a[3]
   s23Latch := a[4]
   s23Count := a[5]
   s23On    := a[6]
   s23After := a[7]
   s23Cycle := a[8]
   s23Acc   := a[9]

   NES_ApuRestore( aSt[17] )

return nil
