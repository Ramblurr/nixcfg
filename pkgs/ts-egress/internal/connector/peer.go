package connector

import (
	"net"
	"syscall"
)

// PeerUID returns a Peer check that admits only a Unix socket peer whose
// SO_PEERCRED user is uid.
func PeerUID(uid uint32) func(net.Conn) bool {
	return func(conn net.Conn) bool {
		uc, ok := conn.(*net.UnixConn)
		if !ok {
			return false
		}
		raw, err := uc.SyscallConn()
		if err != nil {
			return false
		}
		var cred *syscall.Ucred
		var credErr error
		if err := raw.Control(func(fd uintptr) {
			cred, credErr = syscall.GetsockoptUcred(int(fd), syscall.SOL_SOCKET, syscall.SO_PEERCRED)
		}); err != nil || credErr != nil {
			return false
		}
		return cred.Uid == uid
	}
}
