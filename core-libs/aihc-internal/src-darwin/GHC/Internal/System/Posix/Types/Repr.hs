-- | The widths of the POSIX types on Apple platforms.
--
-- A POSIX type is whatever the platform's headers say it is, and the
-- platforms disagree: macOS keeps @mode_t@ and @nlink_t@ at sixteen bits where Linux
-- widened them, and makes @tcflag_t@ a @long@ where Linux keeps an @int@.
-- Each width therefore has one definition per platform rather than a rule,
-- and 'System.Posix.Types' names these aliases instead of a concrete width.
--
-- The numbers come from the platform's own headers, and the spec suite
-- checks them: it turns this module into a C file of static assertions and
-- compiles it against the real headers of the platform it runs on, so a
-- wrong width fails a test rather than silently passing the wrong number of
-- bytes across the FFI.
module GHC.Internal.System.Posix.Types.Repr
  ( CBlkCntRep,
    CBlkSizeRep,
    CCcRep,
    CClockIdRep,
    CDevRep,
    CFsBlkCntRep,
    CFsFilCntRep,
    CGidRep,
    CIdRep,
    CInoRep,
    CKeyRep,
    CModeRep,
    CNfdsRep,
    CNlinkRep,
    COffRep,
    CPidRep,
    CRLimRep,
    CSocklenRep,
    CSpeedRep,
    CTcflagRep,
    CUidRep,
  )
where

import GHC.Internal.Int (Int32, Int64)
import GHC.Internal.Word (Word16, Word32, Word64, Word8)

-- | @blkcnt_t@: a signed 64-bit count of blocks.
type CBlkCntRep = Int64

-- | @blksize_t@: a signed 32-bit block size.
type CBlkSizeRep = Int32

-- | @cc_t@: an unsigned byte of terminal control.
type CCcRep = Word8

-- | @clockid_t@: an unsigned 32-bit clock id, the C enum of @time.h@.
type CClockIdRep = Word32

-- | @dev_t@: a signed 32-bit device number.
type CDevRep = Int32

-- | @fsblkcnt_t@: an unsigned 32-bit file-system block count.
type CFsBlkCntRep = Word32

-- | @fsfilcnt_t@: an unsigned 32-bit file-system file count.
type CFsFilCntRep = Word32

-- | @gid_t@: an unsigned 32-bit group id.
type CGidRep = Word32

-- | @id_t@: an unsigned 32-bit user or group id.
type CIdRep = Word32

-- | @ino_t@: an unsigned 64-bit inode number.
type CInoRep = Word64

-- | @key_t@: a signed 32-bit IPC key.
type CKeyRep = Int32

-- | @mode_t@: an unsigned 16-bit file mode.
type CModeRep = Word16

-- | @nfds_t@: an unsigned 32-bit descriptor count.
type CNfdsRep = Word32

-- | @nlink_t@: an unsigned 16-bit link count.
type CNlinkRep = Word16

-- | @off_t@: a signed 64-bit file offset.
type COffRep = Int64

-- | @pid_t@: a signed 32-bit process id.
type CPidRep = Int32

-- | @rlim_t@: an unsigned 64-bit resource limit.
type CRLimRep = Word64

-- | @socklen_t@: an unsigned 32-bit socket address length.
type CSocklenRep = Word32

-- | @speed_t@: an unsigned 64-bit terminal line speed.
type CSpeedRep = Word64

-- | @tcflag_t@: an unsigned 64-bit terminal mode flag set.
type CTcflagRep = Word64

-- | @uid_t@: an unsigned 32-bit user id.
type CUidRep = Word32
