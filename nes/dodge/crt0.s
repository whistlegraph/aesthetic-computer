; Startup, vectors and NMI for the dodge ROM.
.import _main, zerobss, copydata, initlib
.import __SRAM_START__, __SRAM_SIZE__
.importzp sp
.export _nmi_count, _scroll_y, _bg_color
.export __STARTUP__ : absolute = 1
.export _exit
.export __STACKSTART__ = __SRAM_START__ + __SRAM_SIZE__

.segment "HEADER"
    .byte "NES", $1A
    .byte 2          ; 2 x 16K PRG
    .byte 1          ; 1 x 8K CHR
    .byte $01        ; mapper 0, vertical mirroring
    .byte 0,0,0,0,0,0,0,0,0

.segment "BSS"
_nmi_count: .res 1
_scroll_y:  .res 1
_bg_color:  .res 1

.segment "STARTUP"
start:
    sei
    cld
    ldx #$40
    stx $4017
    ldx #$FF
    txs
    inx
    stx $2000
    stx $2001
    stx $4010
    bit $2002
@wait1:
    bit $2002
    bpl @wait1
    ; clear internal RAM, hide all sprites
    lda #0
    tax
@clear:
    sta $0000,x
    sta $0100,x
    sta $0300,x
    sta $0400,x
    sta $0500,x
    sta $0600,x
    sta $0700,x
    inx
    bne @clear
    lda #$FF
@hide:
    sta $0200,x
    inx
    bne @hide
@wait2:
    bit $2002
    bpl @wait2
    lda #<(__SRAM_START__ + __SRAM_SIZE__)
    sta sp
    lda #>(__SRAM_START__ + __SRAM_SIZE__)
    sta sp+1
    jsr zerobss
    jsr copydata
    jsr initlib
    jsr _main
_exit:
@forever:
    jmp @forever

nmi:
    pha
    txa
    pha
    tya
    pha
    lda #0
    sta $2003
    lda #2
    sta $4014        ; sprite DMA from $0200
    bit $2002
    lda #$3F
    sta $2006
    lda #$00
    sta $2006
    lda _bg_color
    sta $2007
    lda #0
    sta $2005
    lda _scroll_y
    sta $2005
    lda #$80
    sta $2000
    inc _nmi_count
    pla
    tay
    pla
    tax
    pla
    rti

irq:
    rti

.segment "VECTORS"
    .word nmi, start, irq

.segment "CHARS"
    .incbin "chr.bin"
