/*
Emulador NES

Convertido do projeto https://github.com/fogleman/nes

Wagner Nunes da Silva
www.vagucs.com.br

vagucs@gmail.com
vagucs@vagucs.com.br
vagucs@bol.com.br

APU: dois pulsos, triangulo, ruido e DMC.

Ideias que dao o desempenho:

- Nada e feito por ciclo. As amostras so sao geradas quando algo muda (escrita em
  registrador, passo do sequenciador, fim do frame), em um bloco por canal.
- Cada canal soma o seu bloco em sBuf; canal mudo nao custa nada.
- Pulso e ruido usam a media do sinal dentro da amostra, e nao o valor de um
  instante. Isso evita o chiado nas notas agudas.

O tempo e contado em pontos da PPU desde o inicio do frame (3 por ciclo de CPU).
*/

#define DOTS_POR_SEGUNDO  5369318
#define DOTS_SEQUENCIA    22371     // passo do sequenciador, perto de 240 Hz

// peso de cada canal, aproximacao linear do misturador do NES
#define PESO_PULSO  246.4
#define PESO_TRI    278.8
#define PESO_RUIDO  161.9
#define PESO_DMC    109.8
// o PCM do MMC5 tem 8 bits e chega ao dobro do volume do DMC
#define PESO_PCM    109.8

// posicoes dos canais de pulso e ruido
#define CH_ON       1    // ligado em 4015
#define CH_LEN      2    // contador de duracao
#define CH_HALT     3    // para a duracao / repete o envelope
#define CH_CONST    4    // volume constante
#define CH_VOL      5
#define CH_START    6    // reinicia o envelope
#define CH_DIV      7
#define CH_DECAY    8
#define CH_PERIOD   9
#define CH_PHASE   10
#define CH_WIDTH   11    // parte alta da onda, em oitavos
#define CH_SWON    12
#define CH_SWPER   13
#define CH_SWNEG   14
#define CH_SWSHIFT 15
#define CH_SWRELOAD 16
#define CH_SWDIV   17
#define CH_FIRST   18    // 1 no pulso 1, que nega em complemento de um

static sM                          // memoria da CPU, para o DMC
static sBuf, sCount := 0           // amostras do frame
static sRate := 44100, sStep       // pontos por amostra
static sNext := 0                  // ponto da proxima amostra
static sSeqDot, sSeqPos, sFive, sInhibit
static sFrameIrq := .f., sDmcIrq := .f.
static sHpIn := 0, sHpOut := 0     // filtro que tira o nivel continuo

static sP1, sP2, sNo
static sNoMode, sNoPos

static sTriOn, sTriLen, sTriHalt, sTriReload, sTriCount, sTriStart, sTriPeriod, sTriPhase

static sDmcOn, sDmcIrqOn, sDmcLoop, sDmcPeriod, sDmcLevel, sDmcAddr, sDmcSize
static sDmcPos, sDmcLeft, sDmcByte, sDmcBits, sDmcAcc

static sLenTab := { 10, 254, 20, 2, 40, 4, 80, 6, 160, 8, 60, 10, 14, 12, 26, 14, ;
                    12, 16, 24, 18, 48, 20, 96, 22, 192, 24, 72, 26, 16, 28, 32, 30 }
static sTriTab := { 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0, ;
                    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15 }
static sNoTab  := { 4, 8, 16, 32, 64, 96, 128, 160, 202, 254, 380, 508, 762, 1016, 2034, 4068 }
static sDmcTab := { 428, 380, 340, 320, 286, 254, 226, 214, 190, 160, 142, 128, 106, 84, 72, 54 }

// canais extras do MMC5: dois pulsos e PCM. Saem com a polaridade invertida
static sMmc5 := .f., sE1, sE2, sPcm

// sequencias do ruido: valor e soma acumulada
static sNoBit1, sNoSum1, sNoBit2, sNoSum2

function NES_ApuInit( M, lMmc5 )

   sM := M
   if sNoBit1 == nil
      NES_NoiseTable( 1, 32767, @sNoBit1, @sNoSum1 )
      NES_NoiseTable( 6, 93, @sNoBit2, @sNoSum2 )
   endif

   sBuf := array( 4096 )
   aFill( sBuf, 0 )
   sCount := 0
   sNext := 0
   NES_ApuRate( 44100 )

   sP1 := NES_NewChannel()
   sP2 := NES_NewChannel()
   sNo := NES_NewChannel()
   sP1[ CH_FIRST ] := 1
   sMmc5 := lMmc5 == .t.
   sE1 := NES_NewChannel()
   sE2 := NES_NewChannel()
   // sem varredura: assim NES_Pulse nunca silencia por causa dela
   sE1[ CH_SWNEG ] := .t.
   sE2[ CH_SWNEG ] := .t.
   sPcm := 0
   sNo[ CH_PERIOD ] := 4
   sNoMode := .f.
   sNoPos := 0

   sTriOn := .f.
   sTriLen := 0
   sTriHalt := .f.
   sTriReload := 0
   sTriCount := 0
   sTriStart := .f.
   sTriPeriod := 0
   sTriPhase := 0

   sDmcOn := .f.
   sDmcIrqOn := .f.
   sDmcLoop := .f.
   sDmcPeriod := 428
   sDmcLevel := 0
   sDmcAddr := 0xC000
   sDmcSize := 1
   sDmcPos := 0xC000
   sDmcLeft := 0
   sDmcByte := 0
   sDmcBits := 0
   sDmcAcc := 0

   sSeqDot := DOTS_SEQUENCIA
   sSeqPos := 0
   sFive := .f.
   sInhibit := .f.
   sFrameIrq := .f.
   sDmcIrq := .f.
   sHpIn := 15 * PESO_TRI   // nivel do triangulo parado, para nao estalar ao ligar
   sHpOut := 0

return nil

// Taxa em amostras por segundo. Pode variar um pouco para acompanhar a placa de som
function NES_ApuRate( nRate )
   sRate := nRate
   sStep := DOTS_POR_SEGUNDO / nRate
return nil

function NES_ApuBuffer()
return sBuf

function NES_ApuCount()
return sCount

static function NES_NewChannel()
return { .f., 0, .f., .f., 0, .f., 0, 0, 0, 0, 1, .f., 0, .f., 0, .f., 0, 0 }

// Gera a sequencia do registrador de deslocamento. nTap: bit usado na realimentacao
static procedure NES_NoiseTable( nTap, nLen, aBit, aSum )
   local i, n := 1, nSum := 0
   // sobra no fim para somar uma amostra inteira sem dar a volta
   aBit := array( nLen + 16 )
   aSum := array( nLen + 16 )
   for i := 1 to nLen + 16
      aBit[i] := 1 - hb_bitAnd( n, 1 )
      aSum[i] := nSum
      nSum += aBit[i]
      n := hb_bitShift( n, -1 ) + ;
           hb_bitXor( hb_bitAnd( n, 1 ), hb_bitAnd( hb_bitShift( n, -nTap ), 1 ) ) * 16384
   next
return

// ------------------------------------------------------------------ Tempo

function NES_ApuBeginFrame()
   sCount := 0
return nil

// Fecha o frame, que durou nFrame pontos, e filtra as amostras
function NES_ApuEndFrame( nDot, nFrame )
   local i, B := sBuf, v, nIn := sHpIn, nOut := sHpOut

   NES_ApuSync( nDot )
   sSeqDot -= nFrame
   sNext -= nFrame

   for i := 1 to sCount
      v := B[i]
      B[i] := nOut := nOut * 0.996 + v - nIn
      nIn := v
   next
   sHpIn := nIn
   sHpOut := nOut

return nil

// Chamada uma vez por linha. Retorna .T. se ha interrupcao pendente
function NES_ApuTick( nDot )
   if nDot >= sSeqDot .or. ( sDmcIrqOn .and. sDmcLeft > 0 )
      NES_ApuSync( nDot )
   endif
return sFrameIrq .or. sDmcIrq

// Gera o som ate o ponto nDot, passando pelos passos do sequenciador
static procedure NES_ApuSync( nDot )

   do while sSeqDot <= nDot
      NES_Generate( sSeqDot )
      sSeqDot += DOTS_SEQUENCIA
      if sMmc5
         // envelope e duracao a 240 Hz fixos
         NES_Envelope( sE1 )
         NES_Envelope( sE2 )
         NES_Length( sE1 )
         NES_Length( sE2 )
      endif
      if sFive
         // cinco passos; o quarto nao faz nada
         if sSeqPos != 3
            NES_QuarterFrame()
         endif
         if sSeqPos == 1 .or. sSeqPos == 4
            NES_HalfFrame()
         endif
         sSeqPos := iif( sSeqPos == 4, 0, sSeqPos + 1 )
      else
         NES_QuarterFrame()
         if sSeqPos == 1 .or. sSeqPos == 3
            NES_HalfFrame()
         endif
         if sSeqPos == 3 .and. ! sInhibit
            sFrameIrq := .t.
         endif
         sSeqPos := iif( sSeqPos == 3, 0, sSeqPos + 1 )
      endif
   enddo
   NES_Generate( nDot )

return

static procedure NES_QuarterFrame()
   NES_Envelope( sP1 )
   NES_Envelope( sP2 )
   NES_Envelope( sNo )
   if sTriStart
      sTriCount := sTriReload
   elseif sTriCount > 0
      sTriCount--
   endif
   if ! sTriHalt
      sTriStart := .f.
   endif
return

static procedure NES_HalfFrame()
   NES_Length( sP1 )
   NES_Length( sP2 )
   NES_Length( sNo )
   if ! sTriHalt .and. sTriLen > 0
      sTriLen--
   endif
   NES_Sweep( sP1 )
   NES_Sweep( sP2 )
return

static procedure NES_Envelope( aCh )
   if aCh[ CH_START ]
      aCh[ CH_START ] := .f.
      aCh[ CH_DECAY ] := 15
      aCh[ CH_DIV ] := aCh[ CH_VOL ]
   elseif aCh[ CH_DIV ] > 0
      aCh[ CH_DIV ]--
   else
      aCh[ CH_DIV ] := aCh[ CH_VOL ]
      if aCh[ CH_DECAY ] > 0
         aCh[ CH_DECAY ]--
      elseif aCh[ CH_HALT ]
         aCh[ CH_DECAY ] := 15
      endif
   endif
return

static procedure NES_Length( aCh )
   if ! aCh[ CH_HALT ] .and. aCh[ CH_LEN ] > 0
      aCh[ CH_LEN ]--
   endif
return

static function NES_SweepTarget( aCh )
   local n := hb_bitShift( aCh[ CH_PERIOD ], -aCh[ CH_SWSHIFT ] )
return iif( aCh[ CH_SWNEG ], aCh[ CH_PERIOD ] - n - aCh[ CH_FIRST ], aCh[ CH_PERIOD ] + n )

static procedure NES_Sweep( aCh )
   local n
   if aCh[ CH_SWDIV ] == 0 .and. aCh[ CH_SWON ] .and. aCh[ CH_SWSHIFT ] > 0 .and. aCh[ CH_PERIOD ] >= 8
      n := NES_SweepTarget( aCh )
      if n <= 0x7FF
         aCh[ CH_PERIOD ] := Max( n, 0 )
      endif
   endif
   if aCh[ CH_SWDIV ] == 0 .or. aCh[ CH_SWRELOAD ]
      aCh[ CH_SWDIV ] := aCh[ CH_SWPER ]
      aCh[ CH_SWRELOAD ] := .f.
   else
      aCh[ CH_SWDIV ]--
   endif
return

// ---------------------------------------------------------------- Amostras

static procedure NES_Generate( nDot )
   local nFrom := sCount + 1, nTo, n, i, B, v

   if sNext > nDot
      return
   endif

   n := Int( ( nDot - sNext ) / sStep ) + 1
   sNext += n * sStep
   nTo := Min( sCount + n, Len( sBuf ) )
   sCount := nTo

   // o que nao muda dentro do bloco: DMC parado e triangulo parado na posicao
   v := 0
   if sDmcLeft == 0 .and. sDmcBits == 0
      v := sDmcLevel * PESO_DMC
   endif
   v -= sPcm * PESO_PCM
   if sTriLen == 0 .or. sTriCount == 0 .or. sTriPeriod < 2
      v += sTriTab[ Int( sTriPhase ) + 1 ] * PESO_TRI
      aFill( sBuf, v, nFrom, nTo - nFrom + 1 )
   else
      B := sBuf
      n := sTriPhase
      i := sStep / 3 / ( sTriPeriod + 1 )
      NES_Triangle( B, nFrom, nTo, n, i, v )
   endif

   NES_Pulse( sP1, nFrom, nTo, PESO_PULSO )
   NES_Pulse( sP2, nFrom, nTo, PESO_PULSO )
   if sMmc5
      NES_Pulse( sE1, nFrom, nTo, -PESO_PULSO )
      NES_Pulse( sE2, nFrom, nTo, -PESO_PULSO )
   endif
   NES_Noise( nFrom, nTo )
   if sDmcLeft > 0 .or. sDmcBits > 0
      NES_Dmc( nFrom, nTo )
   endif

return

static procedure NES_Triangle( B, nFrom, nTo, nPhase, nInc, nBase )
   local i, T := array( 32 )
   for i := 1 to 32
      T[i] := sTriTab[i] * PESO_TRI + nBase
   next
   for i := nFrom to nTo
      B[i] := T[ nPhase + 1 ]   // o indice descarta a fracao
      nPhase += nInc
      if nPhase >= 32
         nPhase -= 32
      endif
   next
   sTriPhase := nPhase
return

static function NES_Volume( aCh )
return iif( aCh[ CH_CONST ], aCh[ CH_VOL ], aCh[ CH_DECAY ] )

static procedure NES_Pulse( aCh, nFrom, nTo, nPeso )
   local B := sBuf, i, p, q, s, w, v, u

   if aCh[ CH_LEN ] == 0 .or. aCh[ CH_PERIOD ] < 8 .or. ;
      ( ! aCh[ CH_SWNEG ] .and. NES_SweepTarget( aCh ) > 0x7FF )
      return
   endif
   v := NES_Volume( aCh ) * nPeso
   if v == 0
      return
   endif

   p := aCh[ CH_PHASE ]
   w := aCh[ CH_WIDTH ]
   s := sStep / 6 / ( aCh[ CH_PERIOD ] + 1 )
   u := v / s

   for i := nFrom to nTo
      q := p + s
      if q <= w
         B[i] += v
      elseif p < w
         // desce dentro da amostra
         B[i] += ( w - p + iif( q > 8, q - 8, 0 ) ) * u
      elseif q > 8
         // sobe dentro da amostra
         B[i] += Min( q - 8, w ) * u
      endif
      p := iif( q >= 8, q - 8, q )
   next
   aCh[ CH_PHASE ] := p
return

static procedure NES_Noise( nFrom, nTo )
   local B := sBuf, i, v, s, p, T, nLen, n

   if sNo[ CH_LEN ] == 0
      return
   endif
   v := NES_Volume( sNo ) * PESO_RUIDO
   if v == 0
      return
   endif

   nLen := iif( sNoMode, 93, 32767 )
   s := sStep / 3 / sNo[ CH_PERIOD ]
   p := sNoPos
   if p >= nLen
      p := p % nLen
   endif

   if s <= 1
      T := iif( sNoMode, sNoBit2, sNoBit1 )
      for i := nFrom to nTo
         B[i] += T[ p + 1 ] * v
         p += s
         if p >= nLen
            p -= nLen
         endif
      next
   else
      // varias mudancas por amostra: usa a media
      T := iif( sNoMode, sNoSum2, sNoSum1 )
      v /= s
      for i := nFrom to nTo
         n := T[ p + 1 ]
         p += s
         B[i] += ( T[ p + 1 ] - n ) * v
         if p >= nLen
            p -= nLen
         endif
      next
   endif
   sNoPos := p
return

static procedure NES_Dmc( nFrom, nTo )
   local B := sBuf, i, s := sStep / 3 / sDmcPeriod, a := sDmcAcc, v := sDmcLevel * PESO_DMC

   for i := nFrom to nTo
      B[i] += v
      a += s
      if a >= 1
         a -= 1
         if sDmcBits == 0 .and. sDmcLeft > 0
            sDmcByte := sM[ sDmcPos + 1 ]
            sDmcBits := 8
            sDmcPos := iif( sDmcPos == 0xFFFF, 0x8000, sDmcPos + 1 )
            sDmcLeft--
            if sDmcLeft == 0
               if sDmcLoop
                  sDmcPos := sDmcAddr
                  sDmcLeft := sDmcSize
               elseif sDmcIrqOn
                  sDmcIrq := .t.
               endif
            endif
         endif
         if sDmcBits > 0
            if hb_bitAnd( sDmcByte, 1 ) == 1
               if sDmcLevel <= 125
                  sDmcLevel += 2
               endif
            elseif sDmcLevel >= 2
               sDmcLevel -= 2
            endif
            sDmcByte := hb_bitShift( sDmcByte, -1 )
            sDmcBits--
            v := sDmcLevel * PESO_DMC
         endif
      endif
   next
   sDmcAcc := a
return

// ------------------------------------------------------------- Registradores

// 4015
function NES_ApuRead( nDot )
   local n
   NES_ApuSync( nDot )
   n := iif( sP1[ CH_LEN ] > 0, 1, 0 ) + iif( sP2[ CH_LEN ] > 0, 2, 0 ) + ;
        iif( sTriLen > 0, 4, 0 ) + iif( sNo[ CH_LEN ] > 0, 8, 0 ) + ;
        iif( sDmcLeft > 0, 16, 0 ) + iif( sFrameIrq, 64, 0 ) + iif( sDmcIrq, 128, 0 )
   sFrameIrq := .f.
return n

function NES_ApuWrite( nAd, value, nDot )

   NES_ApuSync( nDot )

   // o endereco pode chegar como double, que o SWITCH nao aceita
   switch hb_bitAnd( nAd, 0xFFFF )
   case 0x4000
      NES_WriteCtrl( sP1, value )
      exit
   case 0x4001
      NES_WriteSweep( sP1, value )
      exit
   case 0x4002
      NES_WriteLow( sP1, value )
      exit
   case 0x4003
      NES_WriteHigh( sP1, value )
      exit
   case 0x4004
      NES_WriteCtrl( sP2, value )
      exit
   case 0x4005
      NES_WriteSweep( sP2, value )
      exit
   case 0x4006
      NES_WriteLow( sP2, value )
      exit
   case 0x4007
      NES_WriteHigh( sP2, value )
      exit
   case 0x4008
      sTriHalt := value >= 0x80
      sTriReload := hb_bitAnd( value, 0x7F )
      exit
   case 0x400A
      sTriPeriod := hb_bitAnd( sTriPeriod, 0x700 ) + value
      exit
   case 0x400B
      sTriPeriod := hb_bitAnd( sTriPeriod, 0xFF ) + hb_bitAnd( value, 7 ) * 256
      if sTriOn
         sTriLen := sLenTab[ hb_bitShift( value, -3 ) + 1 ]
      endif
      sTriStart := .t.
      exit
   case 0x400C
      NES_WriteEnv( sNo, value )
      exit
   case 0x400E
      sNoMode := value >= 0x80
      sNo[ CH_PERIOD ] := sNoTab[ hb_bitAnd( value, 15 ) + 1 ]
      exit
   case 0x400F
      if sNo[ CH_ON ]
         sNo[ CH_LEN ] := sLenTab[ hb_bitShift( value, -3 ) + 1 ]
      endif
      sNo[ CH_START ] := .t.
      exit
   case 0x4010
      sDmcIrqOn := value >= 0x80
      sDmcLoop := hb_bitAnd( value, 0x40 ) != 0
      sDmcPeriod := sDmcTab[ hb_bitAnd( value, 15 ) + 1 ]
      if ! sDmcIrqOn
         sDmcIrq := .f.
      endif
      exit
   case 0x4011
      sDmcLevel := hb_bitAnd( value, 0x7F )
      exit
   case 0x4012
      sDmcAddr := 0xC000 + value * 64
      exit
   case 0x4013
      sDmcSize := value * 16 + 1
      exit
   case 0x4015
      NES_WriteStatus( value )
      exit
   case 0x4017
      sFive := value >= 0x80
      sInhibit := hb_bitAnd( value, 0x40 ) != 0
      if sInhibit
         sFrameIrq := .f.
      endif
      sSeqPos := 0
      sSeqDot := nDot + DOTS_SEQUENCIA
      if sFive
         NES_QuarterFrame()
         NES_HalfFrame()
      endif
      exit
   endswitch

return nil

// 5015
function NES_ApuXRead( nDot )
   NES_ApuSync( nDot )
return iif( sE1[ CH_LEN ] > 0, 1, 0 ) + iif( sE2[ CH_LEN ] > 0, 2, 0 )

// 5000 a 5015
function NES_ApuXWrite( nAd, value, nDot )

   NES_ApuSync( nDot )

   switch hb_bitAnd( nAd, 0x1F )
   case 0x00
      NES_WriteCtrl( sE1, value )
      exit
   case 0x02
      NES_WriteLow( sE1, value )
      exit
   case 0x03
      NES_WriteHigh( sE1, value )
      exit
   case 0x04
      NES_WriteCtrl( sE2, value )
      exit
   case 0x06
      NES_WriteLow( sE2, value )
      exit
   case 0x07
      NES_WriteHigh( sE2, value )
      exit
   case 0x11
      // zero nao muda a saida
      if value != 0
         sPcm := value
      endif
      exit
   case 0x15
      sE1[ CH_ON ] := hb_bitAnd( value, 1 ) != 0
      sE2[ CH_ON ] := hb_bitAnd( value, 2 ) != 0
      if ! sE1[ CH_ON ]
         sE1[ CH_LEN ] := 0
      endif
      if ! sE2[ CH_ON ]
         sE2[ CH_LEN ] := 0
      endif
      exit
   endswitch

return nil

static procedure NES_WriteEnv( aCh, value )
   aCh[ CH_HALT ]  := hb_bitAnd( value, 0x20 ) != 0
   aCh[ CH_CONST ] := hb_bitAnd( value, 0x10 ) != 0
   aCh[ CH_VOL ]   := hb_bitAnd( value, 0x0F )
return

static procedure NES_WriteCtrl( aCh, value )
   NES_WriteEnv( aCh, value )
   // 12,5%, 25%, 50% e 75%
   aCh[ CH_WIDTH ] := { 1, 2, 4, 6 }[ hb_bitShift( value, -6 ) + 1 ]
return

static procedure NES_WriteSweep( aCh, value )
   aCh[ CH_SWON ]     := value >= 0x80
   aCh[ CH_SWPER ]    := hb_bitAnd( hb_bitShift( value, -4 ), 7 )
   aCh[ CH_SWNEG ]    := hb_bitAnd( value, 8 ) != 0
   aCh[ CH_SWSHIFT ]  := hb_bitAnd( value, 7 )
   aCh[ CH_SWRELOAD ] := .t.
return

static procedure NES_WriteLow( aCh, value )
   aCh[ CH_PERIOD ] := hb_bitAnd( aCh[ CH_PERIOD ], 0x700 ) + value
return

static procedure NES_WriteHigh( aCh, value )
   aCh[ CH_PERIOD ] := hb_bitAnd( aCh[ CH_PERIOD ], 0xFF ) + hb_bitAnd( value, 7 ) * 256
   if aCh[ CH_ON ]
      aCh[ CH_LEN ] := sLenTab[ hb_bitShift( value, -3 ) + 1 ]
   endif
   aCh[ CH_START ] := .t.
   aCh[ CH_PHASE ] := 0
return

static procedure NES_WriteStatus( value )
   sP1[ CH_ON ] := hb_bitAnd( value, 1 ) != 0
   sP2[ CH_ON ] := hb_bitAnd( value, 2 ) != 0
   sTriOn       := hb_bitAnd( value, 4 ) != 0
   sNo[ CH_ON ] := hb_bitAnd( value, 8 ) != 0
   sDmcOn       := hb_bitAnd( value, 16 ) != 0
   if ! sP1[ CH_ON ]
      sP1[ CH_LEN ] := 0
   endif
   if ! sP2[ CH_ON ]
      sP2[ CH_LEN ] := 0
   endif
   if ! sTriOn
      sTriLen := 0
   endif
   if ! sNo[ CH_ON ]
      sNo[ CH_LEN ] := 0
   endif
   sDmcIrq := .f.
   if ! sDmcOn
      sDmcLeft := 0
   elseif sDmcLeft == 0
      sDmcPos := sDmcAddr
      sDmcLeft := sDmcSize
   endif
return

// ------------------------------------------------------------------ Estado

function NES_ApuState()
return { { sNext, sSeqDot, sSeqPos, sFive, sInhibit, sFrameIrq, sDmcIrq, sHpIn, sHpOut }, ;
         sP1, sP2, sNo, { sNoMode, sNoPos }, ;
         { sTriOn, sTriLen, sTriHalt, sTriReload, sTriCount, sTriStart, sTriPeriod, sTriPhase }, ;
         { sDmcOn, sDmcIrqOn, sDmcLoop, sDmcPeriod, sDmcLevel, sDmcAddr, sDmcSize, ;
           sDmcPos, sDmcLeft, sDmcByte, sDmcBits, sDmcAcc }, ;
         { sE1, sE2, sPcm } }

function NES_ApuRestore( aSt )
   local a := aSt[1]

   sNext     := a[1]
   sSeqDot   := a[2]
   sSeqPos   := a[3]
   sFive     := a[4]
   sInhibit  := a[5]
   sFrameIrq := a[6]
   sDmcIrq   := a[7]
   sHpIn     := a[8]
   sHpOut    := a[9]

   sP1 := aSt[2]
   sP2 := aSt[3]
   sNo := aSt[4]
   sNoMode := aSt[5][1]
   sNoPos  := aSt[5][2]

   a := aSt[6]
   sTriOn     := a[1]
   sTriLen    := a[2]
   sTriHalt   := a[3]
   sTriReload := a[4]
   sTriCount  := a[5]
   sTriStart  := a[6]
   sTriPeriod := a[7]
   sTriPhase  := a[8]

   a := aSt[7]
   sDmcOn     := a[1]
   sDmcIrqOn  := a[2]
   sDmcLoop   := a[3]
   sDmcPeriod := a[4]
   sDmcLevel  := a[5]
   sDmcAddr   := a[6]
   sDmcSize   := a[7]
   sDmcPos    := a[8]
   sDmcLeft   := a[9]
   sDmcByte   := a[10]
   sDmcBits   := a[11]
   sDmcAcc    := a[12]

   // arquivos antigos nao tem os canais do MMC5
   if Len( aSt ) >= 8
      sE1  := aSt[8][1]
      sE2  := aSt[8][2]
      sPcm := aSt[8][3]
   endif
   sCount := 0

return nil
