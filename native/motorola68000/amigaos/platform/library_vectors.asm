; Amiga library jump-table displacements; callers supply the matching A6 base.
; @opforge-owner: opforge.platform.library_vectors
	.module opforge.platform.library_vectors
	.cpu 68020
	.pub
EXEC_ALLOC_MEM = -198
EXEC_FREE_MEM = -210
EXEC_AVAIL_MEM = -216
EXEC_OPEN_LIBRARY = -552
EXEC_CLOSE_LIBRARY = -414
EXEC_OPEN_DEVICE = -444
EXEC_CLOSE_DEVICE = -450
EXEC_CREATE_IO_REQUEST = -654
EXEC_DELETE_IO_REQUEST = -660
EXEC_CREATE_MSG_PORT = -666
EXEC_DELETE_MSG_PORT = -672
DOS_OPEN = -30
DOS_CLOSE = -36
DOS_READ = -42
DOS_WRITE = -48
DOS_OUTPUT = -60
DOS_LOCK = -84
DOS_UNLOCK = -90
DOS_EXAMINE = -102
DOS_EX_NEXT = -108
DOS_IOERR = -132
DOS_DATE_STAMP = -192
DOS_PUT_STR = -948
	.endmodule
