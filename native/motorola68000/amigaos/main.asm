; Native opForge product composition. Package assets are selected at build time.
	.module main
	.cpu 68020
	.use opforge.cli.entry as cli
.ifdef OPFORGE_LINK_LIBOPFORGE
	.linklib "libopforge.lib" from "opforge.asm", assemble=opforge.assemble
.else
	.use opforge.assembler.driver (assemble)
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.use opforge.assembler.output.hunk_archive as archive
	.linklib "opforge-hunk.lib", readArchive=opforge.assembler.output.hunk_archive.read
	.linklib "opforge-hunk.lib", releaseArchive=opforge.assembler.output.hunk_archive.release
.endif
.endif
	.section entry, kind=code
	.pub
; AmigaDOS executable entry. Tail-call the Shell adapter with the build catalog.
; D0=exit code on return; preserves D2-D7/A2-A6 through cli.start.
start	.block
.ifndef OPFORGE_LINK_LIBOPFORGE
.ifdef OPFORGE_LINK_HUNK_SERVICES
	move.l #readArchive, archive.ReadTarget
	move.l #releaseArchive, archive.ReleaseTarget
.endif
.endif
	lea Catalog, a0
	lea assemble, a1
	jmp cli.start
	.bend  ; start
	.endsection
	.section data, kind=data
	.align 4
	.include "packages/catalog.i"
	.endsection
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.output "build/opforge", format=hunk, sections=entry, code, front_code, data, bss
.else
	.output "build/opforge", format=hunk, sections=entry, code, data, bss
.endif
	.endmodule
