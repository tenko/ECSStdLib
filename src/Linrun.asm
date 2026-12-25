; Extra Linux AMD64 system calls

#define system_call0
	.code #0
		mov	eax, #1
		syscall
		ret
#enddef

#define system_call1
	.code #0
		mov	eax, #1
		mov	rdi, [rsp + 8]
		syscall
		ret
#enddef

#define system_call2
	.code #0
		mov	eax, #1
		mov	rdi, [rsp + 8]
		mov	rsi, [rsp + 16]
		syscall
		ret
#enddef

#define system_call3
	.code #0
		mov	eax, #1
		mov	rdi, [rsp + 8]
		mov	rsi, [rsp + 16]
		mov	rdx, [rsp + 24]
		syscall
		ret
#enddef

#define system_call4
	.code #0
		mov	eax, #1
		mov	rdi, [rsp + 8]
		mov	rsi, [rsp + 16]
		mov	rdx, [rsp + 24]
		mov	r10, [rsp + 32]
		syscall
		ret
#enddef

	system_call2	sys_stat, 4
	system_call3	sys_ioctl, 16
	system_call1	sys_pipe, 22
	system_call2	sys_dup2, 33
	system_call0	sys_fork, 57
	system_call4	sys_wait4, 61
	system_call2	sys_kill, 62
	system_call3	sys_execve, 59
#undef system_call0
#undef system_call1
#undef system_call2
#undef system_call3
#undef system_call4
