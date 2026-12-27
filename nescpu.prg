/*
Emulador NES

Convertido do projeto https://github.com/fogleman/nes

Wagner Nunes da Silva
www.vagucs.com.br

vagucs@gmail.com
vagucs@vagucs.com.br
vagucs@bol.com.br

CPU 6502 em uma unica funcao.

- Registradores ficam em LOCAL durante todo o trecho: acesso a LOCAL custa uma
  fracao do acesso a VAR de objeto.
- M e a memoria de 64K ja montada (RAM, SRAM e bancos de PRG); so os enderecos de
  E/S chamam NES_ReadIO / NES_WriteIO.
- Com -gc3 o SWITCH vira comparacao de inteiros em C. Nao troque por DO CASE.
- O operador % devolve double no Harbour: nao use % na expressao de um SWITCH.
- Z guarda o ultimo resultado (flag Z = Z==0) e N_ idem (flag N = N_>=128).
*/

// aReg
//  1 A   2 X   3 Y   4 SP   5 PC   6 C   7 Z   8 I   9 D   10 V   11 N
// 12 ciclos executados   13 .T. = pula lacos de espera

// Executa ate aReg[12] >= nTo. nIrq: 0 nada, 1 NMI, 2 IRQ
function NES_RunCPU( M, aReg, nTo, nIrq )

   local A := aReg[1], X := aReg[2], Y := aReg[3], SP := aReg[4], PC := aReg[5]
   local C := aReg[6], Z := aReg[7], I_ := aReg[8], D := aReg[9], V_ := aReg[10], N_ := aReg[11]
   local n := aReg[12], lIdle := aReg[13]
   local ad, v, t

   if nIrq != 0
      M[257+SP] := hb_bitShift(PC, -8)
      SP := iif(SP == 0, 255, SP-1)
      M[257+SP] := hb_bitAnd(PC, 255)
      SP := iif(SP == 0, 255, SP-1)
      M[257+SP] := C+iif(Z == 0, 2, 0)+I_*4+D*8+32+V_*64+iif(N_ >= 128, 128, 0)
      SP := iif(SP == 0, 255, SP-1)
      I_ := 1
      PC := iif( nIrq == 1, M[65531] + M[65532] * 256, M[65535] + M[65536] * 256 )
      n += 7
   endif

   do while n < nTo

      switch M[PC+1]

      case 0x4C // JMP
         ad := M[PC+2]+M[PC+3]*256
         n += 3
         if ad == PC .and. lIdle .and. n < nTo
            n += Int((nTo-n+2)/3)*3
         endif
         PC := ad
         exit

      case 0xD0 // BNE
         n += 2
         if Z != 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
            // LDA zp/abs(RAM) + desvio para ele mesmo: nada muda ate a interrupcao
            if v > 250 .and. lIdle .and. n < nTo
               if v == 252 .and. M[PC+1] == 165 .and. M[M[PC+2]+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/6)*6
               elseif v == 251 .and. M[PC+1] == 173 .and. M[PC+3] < 32 .and. M[(M[PC+2]+M[PC+3]*256)%2048+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/7)*7
               endif
            endif
         else
            PC += 2
         endif
         exit

      case 0xA5 // LDA
         ad := M[PC+2]
         v := M[ad+1]
         A := Z := N_ := v
         PC += 2
         n += 3
         exit

      case 0xBD // LDA
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xAD // LDA
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xF0 // BEQ
         n += 2
         if Z == 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
            // LDA zp/abs(RAM) + desvio para ele mesmo: nada muda ate a interrupcao
            if v > 250 .and. lIdle .and. n < nTo
               if v == 252 .and. M[PC+1] == 165 .and. M[M[PC+2]+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/6)*6
               elseif v == 251 .and. M[PC+1] == 173 .and. M[PC+3] < 32 .and. M[(M[PC+2]+M[PC+3]*256)%2048+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/7)*7
               endif
            endif
         else
            PC += 2
         endif
         exit

      case 0x85 // STA
         ad := M[PC+2]
         M[ad+1] := A
         PC += 2
         n += 3
         exit

      case 0xA9 // LDA
         v := M[PC+2]
         A := Z := N_ := v
         PC += 2
         n += 2
         exit

      case 0x10 // BPL
         n += 2
         if N_ < 128
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
            // LDA zp/abs(RAM) + desvio para ele mesmo: nada muda ate a interrupcao
            if v > 250 .and. lIdle .and. n < nTo
               if v == 252 .and. M[PC+1] == 165 .and. M[M[PC+2]+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/6)*6
               elseif v == 251 .and. M[PC+1] == 173 .and. M[PC+3] < 32 .and. M[(M[PC+2]+M[PC+3]*256)%2048+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/7)*7
               endif
            endif
         else
            PC += 2
         endif
         exit

      case 0x20 // JSR
         t := PC+2
         M[257+SP] := hb_bitShift(t, -8)
         SP := iif(SP == 0, 255, SP-1)
         M[257+SP] := hb_bitAnd(t, 255)
         SP := iif(SP == 0, 255, SP-1)
         PC := M[PC+2]+M[PC+3]*256
         n += 6
         exit

      case 0x60 // RTS
         SP := iif(SP == 255, 0, SP+1)
         v := M[257+SP]
         SP := iif(SP == 255, 0, SP+1)
         t := M[257+SP]
         PC := v+t*256+1
         n += 6
         exit

      case 0xC9 // CMP
         v := M[PC+2]
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 2
         exit

      case 0x9D // STA
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         if ad < 8192
            M[ad%2048+1] := A
         else
            n += NES_WriteIO(ad, A)
         endif
         PC += 3
         n += 5
         exit

      case 0x99 // STA
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         if ad < 8192
            M[ad%2048+1] := A
         else
            n += NES_WriteIO(ad, A)
         endif
         PC += 3
         n += 5
         exit

      case 0xCA // DEX
         X := Z := N_ := iif(X == 0, 255, X-1)
         PC++
         n += 2
         exit

      case 0x88 // DEY
         Y := Z := N_ := iif(Y == 0, 255, Y-1)
         PC++
         n += 2
         exit

      case 0xC8 // INY
         Y := Z := N_ := iif(Y == 255, 0, Y+1)
         PC++
         n += 2
         exit

      case 0xE8 // INX
         X := Z := N_ := iif(X == 255, 0, X+1)
         PC++
         n += 2
         exit

      case 0xB9 // LDA
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xB1 // LDA
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x29 // AND
         v := M[PC+2]
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 2
         exit

      case 0x8D // STA
         ad := M[PC+2]+M[PC+3]*256
         if ad < 8192
            M[ad%2048+1] := A
         else
            n += NES_WriteIO(ad, A)
         endif
         PC += 3
         n += 4
         exit

      case 0x30 // BMI
         n += 2
         if N_ >= 128
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
            // LDA zp/abs(RAM) + desvio para ele mesmo: nada muda ate a interrupcao
            if v > 250 .and. lIdle .and. n < nTo
               if v == 252 .and. M[PC+1] == 165 .and. M[M[PC+2]+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/6)*6
               elseif v == 251 .and. M[PC+1] == 173 .and. M[PC+3] < 32 .and. M[(M[PC+2]+M[PC+3]*256)%2048+1] == Z .and. hb_bitAnd(hb_bitXor(PC, t), 65280) == 0
                  n += Int((nTo-n)/7)*7
               endif
            endif
         else
            PC += 2
         endif
         exit

      case 0x90 // BCC
         n += 2
         if C == 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
         else
            PC += 2
         endif
         exit

      case 0xB0 // BCS
         n += 2
         if C != 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
         else
            PC += 2
         endif
         exit

      case 0x18 // CLC
         C := 0
         PC++
         n += 2
         exit

      case 0x65 // ADC
         ad := M[PC+2]
         v := M[ad+1]
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 3
         exit

      case 0x69 // ADC
         v := M[PC+2]
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 2
         exit

      case 0x4A // LSR
         v := A
         C := v%2
         v := hb_bitShift(v, -1)
         A := Z := N_ := v
         PC++
         n += 2
         exit

      case 0xE6 // INC
         ad := M[PC+2]
         v := M[ad+1]
         v := iif(v == 255, 0, v+1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0xC6 // DEC
         ad := M[PC+2]
         v := M[ad+1]
         v := iif(v == 0, 255, v-1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x86 // STX
         ad := M[PC+2]
         M[ad+1] := X
         PC += 2
         n += 3
         exit

      case 0xA6 // LDX
         ad := M[PC+2]
         v := M[ad+1]
         X := Z := N_ := v
         PC += 2
         n += 3
         exit

      case 0x00 // BRK
         t := PC+2
         M[257+SP] := hb_bitShift(t, -8)
         SP := iif(SP == 0, 255, SP-1)
         M[257+SP] := hb_bitAnd(t, 255)
         SP := iif(SP == 0, 255, SP-1)
         M[257+SP] := C+iif(Z == 0, 2, 0)+I_*4+D*8+48+V_*64+iif(N_ >= 128, 128, 0)
         SP := iif(SP == 0, 255, SP-1)
         I_ := 1
         PC := M[65535]+M[65536]*256
         n += 7
         exit

      case 0x01 // ORA
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 6
         exit

      case 0x03 // SLO
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 8
         exit

      case 0x04 // NOP
         PC += 2
         n += 3
         exit

      case 0x05 // ORA
         ad := M[PC+2]
         v := M[ad+1]
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 3
         exit

      case 0x06 // ASL
         ad := M[PC+2]
         v := M[ad+1]
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x07 // SLO
         ad := M[PC+2]
         v := M[ad+1]
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 5
         exit

      case 0x08 // PHP
         M[257+SP] := C+iif(Z == 0, 2, 0)+I_*4+D*8+48+V_*64+iif(N_ >= 128, 128, 0)
         SP := iif(SP == 0, 255, SP-1)
         PC++
         n += 3
         exit

      case 0x09 // ORA
         v := M[PC+2]
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 2
         exit

      case 0x0A // ASL
         v := A
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         A := Z := N_ := v
         PC++
         n += 2
         exit

      case 0x0C // NOP
         PC += 3
         n += 4
         exit

      case 0x0D // ORA
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 4
         exit

      case 0x0E // ASL
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0x0F // SLO
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 6
         exit

      case 0x11 // ORA
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 5
         exit

      case 0x13 // SLO
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 8
         exit

      case 0x14 // NOP
         PC += 2
         n += 4
         exit

      case 0x15 // ORA
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 4
         exit

      case 0x16 // ASL
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0x17 // SLO
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         A := Z := N_ := hb_bitOr(A, v)
         PC += 2
         n += 6
         exit

      case 0x19 // ORA
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 4
         exit

      case 0x1A // NOP
         PC++
         n += 2
         exit

      case 0x1B // SLO
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 7
         exit

      case 0x1C // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0x1D // ORA
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 4
         exit

      case 0x1E // ASL
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0x1F // SLO
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitOr(A, v)
         PC += 3
         n += 7
         exit

      case 0x21 // AND
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 6
         exit

      case 0x23 // RLA
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 8
         exit

      case 0x24 // BIT
         ad := M[PC+2]
         v := M[ad+1]
         Z := hb_bitAnd(A, v)
         N_ := v
         V_ := iif(v%128 >= 64, 1, 0)
         PC += 2
         n += 3
         exit

      case 0x25 // AND
         ad := M[PC+2]
         v := M[ad+1]
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 3
         exit

      case 0x26 // ROL
         ad := M[PC+2]
         v := M[ad+1]
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x27 // RLA
         ad := M[PC+2]
         v := M[ad+1]
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 5
         exit

      case 0x28 // PLP
         SP := iif(SP == 255, 0, SP+1)
         t := M[257+SP]
         C := t%2
         Z := iif(hb_bitAnd(t, 2) != 0, 0, 1)
         I_ := iif(hb_bitAnd(t, 4) != 0, 1, 0)
         D := iif(hb_bitAnd(t, 8) != 0, 1, 0)
         V_ := iif(hb_bitAnd(t, 64) != 0, 1, 0)
         N_ := t
         PC++
         n += 4
         exit

      case 0x2A // ROL
         v := A
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         A := Z := N_ := v
         PC++
         n += 2
         exit

      case 0x2C // BIT
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         Z := hb_bitAnd(A, v)
         N_ := v
         V_ := iif(v%128 >= 64, 1, 0)
         PC += 3
         n += 4
         exit

      case 0x2D // AND
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 4
         exit

      case 0x2E // ROL
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0x2F // RLA
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 6
         exit

      case 0x31 // AND
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 5
         exit

      case 0x33 // RLA
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 8
         exit

      case 0x34 // NOP
         PC += 2
         n += 4
         exit

      case 0x35 // AND
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 4
         exit

      case 0x36 // ROL
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0x37 // RLA
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         M[ad+1] := v
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 2
         n += 6
         exit

      case 0x38 // SEC
         C := 1
         PC++
         n += 2
         exit

      case 0x39 // AND
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 4
         exit

      case 0x3A // NOP
         PC++
         n += 2
         exit

      case 0x3B // RLA
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 7
         exit

      case 0x3C // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0x3D // AND
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 4
         exit

      case 0x3E // ROL
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0x3F // RLA
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v += v+C
         if v > 255
            C := 1
            v -= 256
         else
            C := 0
         endif
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitAnd(A, v)
         PC += 3
         n += 7
         exit

      case 0x40 // RTI
         SP := iif(SP == 255, 0, SP+1)
         t := M[257+SP]
         C := t%2
         Z := iif(hb_bitAnd(t, 2) != 0, 0, 1)
         I_ := iif(hb_bitAnd(t, 4) != 0, 1, 0)
         D := iif(hb_bitAnd(t, 8) != 0, 1, 0)
         V_ := iif(hb_bitAnd(t, 64) != 0, 1, 0)
         N_ := t
         SP := iif(SP == 255, 0, SP+1)
         v := M[257+SP]
         SP := iif(SP == 255, 0, SP+1)
         t := M[257+SP]
         PC := v+t*256
         n += 6
         exit

      case 0x41 // EOR
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 6
         exit

      case 0x43 // SRE
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 8
         exit

      case 0x44 // NOP
         PC += 2
         n += 3
         exit

      case 0x45 // EOR
         ad := M[PC+2]
         v := M[ad+1]
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 3
         exit

      case 0x46 // LSR
         ad := M[PC+2]
         v := M[ad+1]
         C := v%2
         v := hb_bitShift(v, -1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x47 // SRE
         ad := M[PC+2]
         v := M[ad+1]
         C := v%2
         v := hb_bitShift(v, -1)
         M[ad+1] := v
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 5
         exit

      case 0x48 // PHA
         M[257+SP] := A
         SP := iif(SP == 0, 255, SP-1)
         PC++
         n += 3
         exit

      case 0x49 // EOR
         v := M[PC+2]
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 2
         exit

      case 0x4D // EOR
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 4
         exit

      case 0x4E // LSR
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0x4F // SRE
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 6
         exit

      case 0x50 // BVC
         n += 2
         if V_ == 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
         else
            PC += 2
         endif
         exit

      case 0x51 // EOR
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 5
         exit

      case 0x53 // SRE
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 8
         exit

      case 0x54 // NOP
         PC += 2
         n += 4
         exit

      case 0x55 // EOR
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 4
         exit

      case 0x56 // LSR
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         C := v%2
         v := hb_bitShift(v, -1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0x57 // SRE
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         C := v%2
         v := hb_bitShift(v, -1)
         M[ad+1] := v
         A := Z := N_ := hb_bitXor(A, v)
         PC += 2
         n += 6
         exit

      case 0x58 // CLI
         I_ := 0
         PC++
         n += 2
         exit

      case 0x59 // EOR
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 4
         exit

      case 0x5A // NOP
         PC++
         n += 2
         exit

      case 0x5B // SRE
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 7
         exit

      case 0x5C // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0x5D // EOR
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 4
         exit

      case 0x5E // LSR
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0x5F // SRE
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         C := v%2
         v := hb_bitShift(v, -1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         A := Z := N_ := hb_bitXor(A, v)
         PC += 3
         n += 7
         exit

      case 0x61 // ADC
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 6
         exit

      case 0x63 // RRA
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 8
         exit

      case 0x64 // NOP
         PC += 2
         n += 3
         exit

      case 0x66 // ROR
         ad := M[PC+2]
         v := M[ad+1]
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0x67 // RRA
         ad := M[PC+2]
         v := M[ad+1]
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         M[ad+1] := v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 5
         exit

      case 0x68 // PLA
         SP := iif(SP == 255, 0, SP+1)
         A := M[257+SP]
         Z := N_ := A
         PC++
         n += 4
         exit

      case 0x6A // ROR
         v := A
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         A := Z := N_ := v
         PC++
         n += 2
         exit

      case 0x6C // JMP
         ad := M[PC+2]+M[PC+3]*256
         t := iif(ad%256 == 255, ad-255, ad+1)
         PC := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))+iif(t < 8192, M[t%2048+1], iif(t >= 24576, M[t+1], NES_ReadIO(t)))*256
         n += 5
         exit

      case 0x6D // ADC
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0x6E // ROR
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0x6F // RRA
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 6
         exit

      case 0x70 // BVS
         n += 2
         if V_ != 0
            v := M[PC+2]
            t := PC+2
            PC := t+iif(v < 128, v, v-256)
            n += iif(hb_bitAnd(hb_bitXor(PC, t), 65280) != 0, 2, 1)
         else
            PC += 2
         endif
         exit

      case 0x71 // ADC
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 5
         exit

      case 0x73 // RRA
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 8
         exit

      case 0x74 // NOP
         PC += 2
         n += 4
         exit

      case 0x75 // ADC
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 4
         exit

      case 0x76 // ROR
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0x77 // RRA
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         M[ad+1] := v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 6
         exit

      case 0x78 // SEI
         I_ := 1
         PC++
         n += 2
         exit

      case 0x79 // ADC
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0x7A // NOP
         PC++
         n += 2
         exit

      case 0x7B // RRA
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 7
         exit

      case 0x7C // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0x7D // ADC
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0x7E // ROR
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0x7F // RRA
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := C*128
         C := v%2
         v := hb_bitShift(v, -1)+t
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 7
         exit

      case 0x80 // NOP
         PC += 2
         n += 2
         exit

      case 0x81 // STA
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         if ad < 8192
            M[ad%2048+1] := A
         else
            n += NES_WriteIO(ad, A)
         endif
         PC += 2
         n += 6
         exit

      case 0x82 // NOP
         PC += 2
         n += 2
         exit

      case 0x83 // SAX
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         if ad < 8192
            M[ad%2048+1] := hb_bitAnd(A, X)
         else
            n += NES_WriteIO(ad, hb_bitAnd(A, X))
         endif
         PC += 2
         n += 6
         exit

      case 0x84 // STY
         ad := M[PC+2]
         M[ad+1] := Y
         PC += 2
         n += 3
         exit

      case 0x87 // SAX
         ad := M[PC+2]
         M[ad+1] := hb_bitAnd(A, X)
         PC += 2
         n += 3
         exit

      case 0x89 // NOP
         PC += 2
         n += 2
         exit

      case 0x8A // TXA
         A := Z := N_ := X
         PC++
         n += 2
         exit

      case 0x8C // STY
         ad := M[PC+2]+M[PC+3]*256
         if ad < 8192
            M[ad%2048+1] := Y
         else
            n += NES_WriteIO(ad, Y)
         endif
         PC += 3
         n += 4
         exit

      case 0x8E // STX
         ad := M[PC+2]+M[PC+3]*256
         if ad < 8192
            M[ad%2048+1] := X
         else
            n += NES_WriteIO(ad, X)
         endif
         PC += 3
         n += 4
         exit

      case 0x8F // SAX
         ad := M[PC+2]+M[PC+3]*256
         if ad < 8192
            M[ad%2048+1] := hb_bitAnd(A, X)
         else
            n += NES_WriteIO(ad, hb_bitAnd(A, X))
         endif
         PC += 3
         n += 4
         exit

      case 0x91 // STA
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         if ad < 8192
            M[ad%2048+1] := A
         else
            n += NES_WriteIO(ad, A)
         endif
         PC += 2
         n += 6
         exit

      case 0x94 // STY
         ad := (M[PC+2]+X)%256
         M[ad+1] := Y
         PC += 2
         n += 4
         exit

      case 0x95 // STA
         ad := (M[PC+2]+X)%256
         M[ad+1] := A
         PC += 2
         n += 4
         exit

      case 0x96 // STX
         ad := (M[PC+2]+Y)%256
         M[ad+1] := X
         PC += 2
         n += 4
         exit

      case 0x97 // SAX
         ad := (M[PC+2]+Y)%256
         M[ad+1] := hb_bitAnd(A, X)
         PC += 2
         n += 4
         exit

      case 0x98 // TYA
         A := Z := N_ := Y
         PC++
         n += 2
         exit

      case 0x9A // TXS
         SP := X
         PC++
         n += 2
         exit

      case 0xA0 // LDY
         v := M[PC+2]
         Y := Z := N_ := v
         PC += 2
         n += 2
         exit

      case 0xA1 // LDA
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0xA2 // LDX
         v := M[PC+2]
         X := Z := N_ := v
         PC += 2
         n += 2
         exit

      case 0xA3 // LAX
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := X := Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0xA4 // LDY
         ad := M[PC+2]
         v := M[ad+1]
         Y := Z := N_ := v
         PC += 2
         n += 3
         exit

      case 0xA7 // LAX
         ad := M[PC+2]
         v := M[ad+1]
         A := X := Z := N_ := v
         PC += 2
         n += 3
         exit

      case 0xA8 // TAY
         Y := Z := N_ := A
         PC++
         n += 2
         exit

      case 0xAA // TAX
         X := Z := N_ := A
         PC++
         n += 2
         exit

      case 0xAC // LDY
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         Y := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xAE // LDX
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         X := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xAF // LAX
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := X := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xB3 // LAX
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := X := Z := N_ := v
         PC += 2
         n += 5
         exit

      case 0xB4 // LDY
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         Y := Z := N_ := v
         PC += 2
         n += 4
         exit

      case 0xB5 // LDA
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         A := Z := N_ := v
         PC += 2
         n += 4
         exit

      case 0xB6 // LDX
         ad := (M[PC+2]+Y)%256
         v := M[ad+1]
         X := Z := N_ := v
         PC += 2
         n += 4
         exit

      case 0xB7 // LAX
         ad := (M[PC+2]+Y)%256
         v := M[ad+1]
         A := X := Z := N_ := v
         PC += 2
         n += 4
         exit

      case 0xB8 // CLV
         V_ := 0
         PC++
         n += 2
         exit

      case 0xBA // TSX
         X := Z := N_ := SP
         PC++
         n += 2
         exit

      case 0xBC // LDY
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         Y := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xBE // LDX
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         X := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xBF // LAX
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         A := X := Z := N_ := v
         PC += 3
         n += 4
         exit

      case 0xC0 // CPY
         v := M[PC+2]
         t := Y-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 2
         exit

      case 0xC1 // CMP
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 6
         exit

      case 0xC2 // NOP
         PC += 2
         n += 2
         exit

      case 0xC3 // DCP
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 8
         exit

      case 0xC4 // CPY
         ad := M[PC+2]
         v := M[ad+1]
         t := Y-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 3
         exit

      case 0xC5 // CMP
         ad := M[PC+2]
         v := M[ad+1]
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 3
         exit

      case 0xC7 // DCP
         ad := M[PC+2]
         v := M[ad+1]
         v := iif(v == 0, 255, v-1)
         M[ad+1] := v
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 5
         exit

      case 0xCC // CPY
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := Y-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 4
         exit

      case 0xCD // CMP
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 4
         exit

      case 0xCE // DEC
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0xCF // DCP
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 6
         exit

      case 0xD1 // CMP
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 5
         exit

      case 0xD3 // DCP
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 8
         exit

      case 0xD4 // NOP
         PC += 2
         n += 4
         exit

      case 0xD5 // CMP
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 4
         exit

      case 0xD6 // DEC
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v := iif(v == 0, 255, v-1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0xD7 // DCP
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v := iif(v == 0, 255, v-1)
         M[ad+1] := v
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 6
         exit

      case 0xD8 // CLD
         D := 0
         PC++
         n += 2
         exit

      case 0xD9 // CMP
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 4
         exit

      case 0xDA // NOP
         PC++
         n += 2
         exit

      case 0xDB // DCP
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 7
         exit

      case 0xDC // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0xDD // CMP
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 4
         exit

      case 0xDE // DEC
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0xDF // DCP
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 0, 255, v-1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         t := A-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 7
         exit

      case 0xE0 // CPX
         v := M[PC+2]
         t := X-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 2
         exit

      case 0xE1 // SBC
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 6
         exit

      case 0xE2 // NOP
         PC += 2
         n += 2
         exit

      case 0xE3 // ISC
         t := (M[PC+2]+X)%256
         ad := M[t+1]+M[(t+1)%256+1]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 8
         exit

      case 0xE4 // CPX
         ad := M[PC+2]
         v := M[ad+1]
         t := X-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 2
         n += 3
         exit

      case 0xE5 // SBC
         ad := M[PC+2]
         v := M[ad+1]
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 3
         exit

      case 0xE7 // ISC
         ad := M[PC+2]
         v := M[ad+1]
         v := iif(v == 255, 0, v+1)
         M[ad+1] := v
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 5
         exit

      case 0xE9 // SBC
         v := M[PC+2]
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 2
         exit

      case 0xEA // NOP
         PC++
         n += 2
         exit

      case 0xEB // SBC
         v := M[PC+2]
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 2
         exit

      case 0xEC // CPX
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         t := X-v
         if t < 0
            C := 0
            t += 256
         else
            C := 1
         endif
         Z := t
         N_ := t
         PC += 3
         n += 4
         exit

      case 0xED // SBC
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0xEE // INC
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 6
         exit

      case 0xEF // ISC
         ad := M[PC+2]+M[PC+3]*256
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 6
         exit

      case 0xF1 // SBC
         t := M[PC+2]
         ad := M[t+1]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 5
         exit

      case 0xF3 // ISC
         t := M[PC+2]
         ad := M[t+1]+Y
         ad := (ad+M[(t+1)%256+1]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 8
         exit

      case 0xF4 // NOP
         PC += 2
         n += 4
         exit

      case 0xF5 // SBC
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 4
         exit

      case 0xF6 // INC
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v := iif(v == 255, 0, v+1)
         M[ad+1] := v
         Z := N_ := v
         PC += 2
         n += 6
         exit

      case 0xF7 // ISC
         ad := (M[PC+2]+X)%256
         v := M[ad+1]
         v := iif(v == 255, 0, v+1)
         M[ad+1] := v
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 2
         n += 6
         exit

      case 0xF8 // SED
         D := 1
         PC++
         n += 2
         exit

      case 0xF9 // SBC
         ad := M[PC+2]+Y
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0xFA // NOP
         PC++
         n += 2
         exit

      case 0xFB // ISC
         ad := M[PC+2]+Y
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 7
         exit

      case 0xFC // NOP
         n += iif(M[PC+2]+X > 255, 5, 4)
         PC += 3
         exit

      case 0xFD // SBC
         ad := M[PC+2]+X
         if ad > 255
            n++
         endif
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 4
         exit

      case 0xFE // INC
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         Z := N_ := v
         PC += 3
         n += 7
         exit

      case 0xFF // ISC
         ad := M[PC+2]+X
         ad := (ad+M[PC+3]*256)%65536
         v := iif(ad < 8192, M[ad%2048+1], iif(ad >= 24576, M[ad+1], NES_ReadIO(ad)))
         v := iif(v == 255, 0, v+1)
         if ad < 8192
            M[ad%2048+1] := v
         else
            n += NES_WriteIO(ad, v)
         endif
         v := 255-v
         t := A+v+C
         V_ := iif(hb_bitAnd(hb_bitXor(A, t), hb_bitXor(v, t), 128) != 0, 1, 0)
         if t > 255
            C := 1
            A := t-256
         else
            C := 0
            A := t
         endif
         Z := A
         N_ := A
         PC += 3
         n += 7
         exit

      otherwise // KIL e nao oficiais instaveis
         PC++
         n += 2
      endswitch

   enddo

   aReg[1] := A
   aReg[2] := X
   aReg[3] := Y
   aReg[4] := SP
   aReg[5] := PC
   aReg[6] := C
   aReg[7] := Z
   aReg[8] := I_
   aReg[9] := D
   aReg[10] := V_
   aReg[11] := N_
   aReg[12] := n

return nil
