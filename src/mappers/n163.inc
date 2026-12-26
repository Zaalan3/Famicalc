;use this as an example for writing mappers going forward
; any mapper specific variables need to go to mapper_area (max. 1.5 kb)

N163.C0 := mapper_area
N163.C1 := mapper_area + 1
N163.C2 := mapper_area + 2
N163.C3 := mapper_area + 3
N163.C4 := mapper_area + 4
N163.C5 := mapper_area + 5
N163.C6 := mapper_area + 6
N163.C7 := mapper_area + 7
N163.C8 := mapper_area + 8
N163.C9 := mapper_area + 9
N163.CA := mapper_area + 10
N163.CB := mapper_area + 11
N163.P0 := mapper_area + 12
N163.P1 := mapper_area + 13
N163.P2 := mapper_area + 14
N163.write_protect := mapper_area + 15

N163.irq_counter := mapper_area + 16
N163.irq_line := mapper_area + 19

N163.wave_ram_ptr := mapper_area + 22
N163.wave_ram := mapper_area + 23

; load default mapper configuration and reset any variables
; iy = rom header ptr
N163.mapper_reset:
	xor a, a
	call prg_load_wram

	xor a, a
	ld e, a
	call prg_bank_swap

	ld a, 1
	ld e, 0
	call prg_bank_swap
	
	ld a, 2
	ld e, 0
	call prg_bank_swap

	ld a, (iy + 10)
    add a, a
    dec a
    ld e, a
	ld a, 3
	call prg_bank_swap

	or a
	sbc hl, hl
	ld (N163.P0), hl

repeat 8
	index = %-1
	ld a, index
	ld (N163.C0+index), a
	ld de, index
	call chr_bank_swap
end repeat

	ld hl, _chr_banks + 510*3
	ld de, ppu_nametables
	ld (hl), de

	ld hl, _chr_banks + 511*3
	ld de, ppu_nametables+2048
	ld (hl), de
	
	ld a, $E0
	ld (N163.C8), a
	ld (N163.C9), a

	ld a, $E1
	ld (N163.CA), a
	ld (N163.CB), a

	ld hl, ppu_nametables
	ld (ppu_nametable_ptr), hl
	ld (ppu_nametable_ptr+3), hl

	ld hl, ppu_nametables+2048
	ld (ppu_nametable_ptr+6), hl
	ld (ppu_nametable_ptr+9), hl

	xor a, a
	ld (N163.write_protect), a
    ld (N163.wave_ram_ptr), a

	ld hl, N163.wave_ram
	ld de, N163.wave_ram+1
	ld (hl), 0
	ld bc, 127
	ldir
	
	or a
	sbc hl, hl
	ld (N163.irq_counter), hl
    
    ld hl, jit_translation_buffer+$58*3
	ld de, N163.irq_counter+129
    ld b, 8
.irq_translation_loop:
	ld (hl), de
    inc hl
    inc hl
    inc hl
    djnz .irq_translation_loop

	ld hl, $800 + 300*2
	ld (N163.irq_line), hl
	ret

; ixl = byte to write.
; de = address
; preserve af, bc, d(0), iy
N163.mapper_write:
	push af
	ld a,d
	cp a,$48
	jr c,.exit
	cp a,$60
	jr nc,.check_reg

	sub a,$48
	rrca
	rrca
	rrca
	and a,11b
	ld l,a
	ld h,3
	mlt hl
	ld de,N163.reg_lut
	add hl,de

	ld hl,(hl)
	ld de,0
	ld e,ixl
	pop af
	jp (hl)

.check_reg:
	cp a,$80
	jr nc,.upper

	ex.sis hl,de
	ld a,h
	rrca
	rrca
	rrca
	and a,11b
	push af
	ld de,jit_nes_ewram-$6000
	add hl,de
	pop af
	ld e,ixl
	call N163.wram_store
	jr .exit

.upper:
    push bc
	ld a,d
	and a,$78
	rrca
	rrca
	rrca
	ld l,a
	ld h,3
	mlt hl
	ld de,N163.bank_lut
	add hl,de

    ld de, .upper_exit
    push de

	ld hl,(hl)
	ld de,0
	ld e,ixl
	jp (hl)

.upper_exit:
    pop bc
.exit:
	pop af
	ld de,0
	ret

N163.mapper_get_write_function:
	ld a, h
	cp a, $48
	jr c, .nofunc
	cp a, $60
	jr nc, .check_reg

	sub a, $48
	rrca
	rrca
	rrca
	and a, 11b
	ld l, a
	ld h, 3
	mlt hl
	ld de, N163.reg_lut
	add hl, de

	ld hl, (hl)
	ld (N163.write_register.smc_func), hl
	ld hl, N163.write_register
	xor a, a
	ret

.check_reg:
	cp a, $80
	jr c, .wram
	and a, $78
	rrca
	rrca
	rrca
	ld (N163.write_reg_indexed.smc_index), a

	ld l, a
	ld h, 3
	mlt hl
	ld de, N163.bank_lut
	add hl, de

	ld hl, (hl)
	ld (N163.write_reg_indexed.smc_func), hl
	ld hl, N163.write_reg_indexed
	xor a, a
	ret

.wram:
	ex.sis de, hl
	ld hl, jit_nes_ewram-$6000
	add hl, de
	ld (N163.write_ewram.smc_address), hl

	ld hl, N163.write_ewram
	xor a, a
	ret

.nofunc:
	ld a, 1
	ret

N163.write_register:
	db .end - .start
.start:
	call 0
.smc_func:=$-3
.end:

N163.write_reg_indexed:
	db .end - .start
.start:
    push af
    push bc
	ld a, 0
.smc_index:=$-1
	call 0
.smc_func:=$-3
    pop bc
    pop af
.end:

N163.write_ewram:
	db .end - .start
.start:
	ld hl, 0
.smc_address:=$-3
	call N163.wram_store
.end:

N163.mapper_get_write_region_function:
	ld a, h
	cp a, $48
	jr c, .nofunc
	ld de, (iy+1)
	ld hl, N163.write_region
	ld a, 1
	ret
.nofunc:
	ld a, $FF
	ret

N163.write_region:
	db .end - .start
.start:
	ld ixl, e
	ex de, hl
	call N163.mapper_write
.end:

N163.mapper_rmw_response:
	ld a, 2
	ret

N163.mapper_test_bankswap:
	ld c, a
	bit 4, c
	ld b, $E0
	jr z, .skip
	dec b
.skip:
	ld a, (iy-1)
	cp a, b
	jr c, .end
	cp a, $F8
	jr nc, .end
	set 7, c

.end:
	ld a, c
	ret

N163.mapper_test_long_branch:
	ld a, h
	xor a, b
	and a, 11100000b
	ret

N163.mapper_test_bank_fixed:
	ld a, $E0 - 1
	cp a, h
	ret

N163.mapper_test_bank_cross:
	ld a, h
	cp a, $80
	ret c

	and a, $1F
	cp a, $1F
    ccf
	ret

N163.mapper_event:
	push af
	ld ix, jit_scanline_vars
	ld hl, (N163.irq_line)
	res.sis scan_event_mapper, (hl)

    push bc
	ld hl, (N163.irq_counter)
    bit 7, h
    jr z, .pop
	res 7, h
	ld de, scanline_cycle_count
	add hl, de
	bit 7, h
	jr z, .store

	ld hl, $7FFF
	set 3, (irq_sources)
.store:
    set 7, h
	ld (N163.irq_counter), hl
.pop:
    pop bc

	; cap at $7FFF
	ld a, h
	cp a, $7F
	jr nz, .schedule
	ld a, l
    inc a
	jr z, .done

.schedule:
	or a, a
	sbc hl, hl
	add.sis hl, sp
	ld de, $800 + 262*2
	or a, a
	sbc hl, de
	add hl, de
	jr c, .set
	ld hl, $800

.set:
	set.sis scan_event_mapper, (hl)
	ld (N163.irq_line), hl
.done:
	pop af
	ld de, 0
	ret

N163.write_irq_l:
    push af
    ld a, e
	ld (N163.irq_counter), a
	jr N163.irq_ack

N163.write_irq_h:
    push af
    ld a, e
	ld (N163.irq_counter + 1), a
N163.irq_ack:
	ld ix, jit_scanline_vars
	res 3, (irq_sources)
	ld hl, (N163.irq_line)
	res.sis scan_event_mapper, (hl)
	jq N163.mapper_event.schedule

N163.write_wave_ram:
	push af
	push bc
	push de
	push hl

	ld c, e
	ld a, (N163.wave_ram_ptr)
	ld b, a
	and a, $7F
    sbc hl, hl
	ld l, a
	ld de, N163.wave_ram
	add hl, de
	ld (hl), c

	bit 7, b
	jr z, .done
	ld a, b
    inc a
	jr z, .done
	ld (N163.wave_ram_ptr), a
.done:
	pop hl
	pop de
	pop bc
	pop af
	ret

N163.wram_store:
	push af
	push bc
	ld a, (N163.write_protect)
	ld b, a
	and a, $F0
	cp a, $40
	jr nz, .blocked

    push hl
    push de
    ld de, jit_nes_ewram
    or a
    sbc hl, de
    ld a, h
    and a, $18
    pop de
    pop hl

.bit_loop:
	or a, a
	jr z, .use_bank
    sub a, $08
    rr b
	jr .bit_loop

.use_bank:
    bit 0, b
	jr nz, .blocked
	ld (hl), e
.blocked:
	pop bc
	pop af
	ret

; b = bank to swap, c = data
N163.chr_apply:
	push af
	push de
	push hl

    bit 3, b
    jp nz, .nt_apply

	ld hl, N163.C0
	ld de, 0
	ld e, b
	add hl, de
	ld (hl), c

	ld a, c
	cp a, $E0
	jr c, .rom

    ld a, (N163.P1)
    bit 2, b
    jr z, .lowbnk

	and a, $80
	jr .gated

.lowbnk:
	and a, $40
.gated:
	jr nz, .rom

.use_ntram:
	ld a, b
	ld de, 510
	bit 0, c
	jr z, .ciram_apply
	inc de
.ciram_apply:
	call chr_bank_swap_render
	jr .done

.rom:
	ld a, b
	ld de, 0
	ld e, c
	call chr_bank_swap_render
.done:
	pop hl
	pop de
	pop af
	ret

.nt_apply:
	ld a, c
	cp a, $E0
	jr c, .done

	push bc
	ld de, ppu_nametables
	bit 0, c
	jr z, .set
	ld de, ppu_nametables+2048
.set:
    res 3, b
	ld l, b
	ld h, 3
	mlt hl
	ld bc, ppu_nametable_ptr
	add hl, bc
	ld (hl), de
	pop bc
	jr .done

N163.chr_reapply:
	push af
	push bc
	push de
	push hl
	ld b, 0
.loop:
	push bc
	ld hl, N163.C0
	ld de, 0
	ld e, b
	add hl, de
	ld c, (hl)
	call N163.chr_apply
	pop bc

	inc b
	ld a, b
	cp a, 8
	jr nz, .loop

	pop hl
	pop de
	pop bc
	pop af
	ret

N163.prg_apply:
	push af
	push bc
	push de
	push hl

	or a
	sbc hl, hl
	ld l, a
	ld bc, N163.P0
	add hl, bc
	ld (hl), e

    res 6, e
    res 7, e
	push af
	call prg_bank_swap
	pop af

	cp a, 1
	jr nz, .done
	call N163.chr_reapply
.done:
	pop hl
	pop de
	pop bc
	pop af
	ret

N163.chr_bank_write:
    ld b, a
    ld c, e
    jp N163.chr_apply

N163.prg_bank_write:
    sub a, 12
    jp N163.prg_apply

N163.protect_write: 
    push af
    ld a, e
    ld (N163.write_protect), a
    ld (N163.wave_ram_ptr), a
    pop af
    ret

N163.reg_lut:
	emit 3: N163.write_wave_ram, N163.write_irq_l, N163.write_irq_h

N163.bank_lut:
	emit 3: N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write
	emit 3: N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write
	emit 3: N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write, N163.chr_bank_write
	emit 3: N163.prg_bank_write, N163.prg_bank_write, N163.prg_bank_write, N163.protect_write

public N163.mapper_write