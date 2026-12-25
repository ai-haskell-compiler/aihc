{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- Discarding a result would read better as void, but Data.Functor imports
-- Prelude, which imports this module.

-- | C error numbers and their IO error forms.
--
-- Each constant is the value the C library of the target gives the error.
-- The numbers differ between the platforms -- @EAGAIN@ is 11 on Linux, 35 on
-- macOS and 6 under WASI -- so none of them is written out here: they come
-- from "GHC.Internal.Foreign.C.Error.Repr", which has one copy per platform and which the
-- cabal file picks between, as it does for the POSIX type widths. An error
-- the platform does not have is @-1@ there, which 'isValidErrno' rejects, as
-- it does in GHC.
--
-- Each constant is therefore an integer literal, so a comparison against one
-- is a comparison against a number rather than a call into C. GHC arrives at
-- the same place by a different road: its configure script writes the
-- numbers into a header its @Foreign.C.Error@ reads through CPP.
--
-- @errno@ itself is a macro over a thread-local location, so 'getErrno'
-- and 'resetErrno' reach it through a runtime shim rather than naming it
-- in a foreign import.
module GHC.Internal.Foreign.C.Error
  ( Errno (..),
    eOK,
    ePERM,
    eNOENT,
    eSRCH,
    eINTR,
    eIO,
    eNXIO,
    e2BIG,
    eNOEXEC,
    eBADF,
    eCHILD,
    eDEADLK,
    eNOMEM,
    eACCES,
    eFAULT,
    eNOTBLK,
    eBUSY,
    eEXIST,
    eXDEV,
    eNODEV,
    eNOTDIR,
    eISDIR,
    eINVAL,
    eNFILE,
    eMFILE,
    eNOTTY,
    eTXTBSY,
    eFBIG,
    eNOSPC,
    eSPIPE,
    eROFS,
    eMLINK,
    ePIPE,
    eDOM,
    eRANGE,
    eAGAIN,
    eINPROGRESS,
    eALREADY,
    eNOTSOCK,
    eDESTADDRREQ,
    eMSGSIZE,
    ePROTOTYPE,
    eNOPROTOOPT,
    ePROTONOSUPPORT,
    eSOCKTNOSUPPORT,
    eNOTSUP,
    ePFNOSUPPORT,
    eAFNOSUPPORT,
    eADDRINUSE,
    eADDRNOTAVAIL,
    eNETDOWN,
    eNETUNREACH,
    eNETRESET,
    eCONNABORTED,
    eCONNRESET,
    eNOBUFS,
    eISCONN,
    eNOTCONN,
    eSHUTDOWN,
    eTOOMANYREFS,
    eTIMEDOUT,
    eCONNREFUSED,
    eLOOP,
    eNAMETOOLONG,
    eHOSTDOWN,
    eHOSTUNREACH,
    eNOTEMPTY,
    ePROCLIM,
    eUSERS,
    eDQUOT,
    eSTALE,
    eREMOTE,
    eBADRPC,
    eRPCMISMATCH,
    ePROGUNAVAIL,
    ePROGMISMATCH,
    ePROCUNAVAIL,
    eNOLCK,
    eNOSYS,
    eFTYPE,
    eIDRM,
    eNOMSG,
    eOPNOTSUPP,
    eILSEQ,
    eBADMSG,
    eMULTIHOP,
    eNODATA,
    eNOLINK,
    eNOSR,
    eNOSTR,
    ePROTO,
    eTIME,
    eADV,
    eCOMM,
    eDIRTY,
    eNONET,
    eREMCHG,
    eRREMOTE,
    eSRMNT,
    eWOULDBLOCK,
    isValidErrno,
    getErrno,
    resetErrno,
    errnoToIOError,
    throwErrno,
    throwErrnoIf,
    throwErrnoIf_,
    throwErrnoIfRetry,
    throwErrnoIfRetry_,
    throwErrnoIfMinus1,
    throwErrnoIfMinus1_,
    throwErrnoIfMinus1Retry,
    throwErrnoIfMinus1Retry_,
    throwErrnoIfRetryMayBlock,
    throwErrnoIfRetryMayBlock_,
    throwErrnoIfMinus1RetryMayBlock,
    throwErrnoIfMinus1RetryMayBlock_,
    throwErrnoIfNull,
    throwErrnoIfNullRetry,
    throwErrnoIfNullRetryMayBlock,
    throwErrnoPath,
    throwErrnoPathIf,
    throwErrnoPathIf_,
    throwErrnoPathIfNull,
    throwErrnoPathIfMinus1,
    throwErrnoPathIfMinus1_,
  )
where

import GHC.Internal.Base (Applicative (..), Monad (..), String, (++))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..), not, (||))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Foreign.C.Error.Repr
import GHC.Internal.Foreign.C.Types (CInt)
import GHC.Internal.IO (FilePath, IO)
import GHC.Internal.IO.Types (Handle, IOError, IOErrorType (..), IOException (..), ioError)
import GHC.Internal.Int (Int)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (Ptr, nullPtr)
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))

-- | An error number of the C library.
newtype Errno = Errno CInt
  deriving newtype (Eq)

-- | Success. No C library names a macro for it, so it is the one constant
-- written out here.
eOK :: Errno
eOK = Errno 0

-- | The errno value for an operation that the process may not do.
ePERM :: Errno
ePERM = Errno cErrnoPERM

-- | The errno value for a file or directory that does not exist.
eNOENT :: Errno
eNOENT = Errno cErrnoNOENT

-- | The errno value for a process that does not exist.
eSRCH :: Errno
eSRCH = Errno cErrnoSRCH

-- | The errno value for a call that the system interrupted.
eINTR :: Errno
eINTR = Errno cErrnoINTR

-- | The errno value for an input or output error.
eIO :: Errno
eIO = Errno cErrnoIO

-- | The errno value for a device or address that does not exist.
eNXIO :: Errno
eNXIO = Errno cErrnoNXIO

-- | The errno value for an argument list that is too long.
e2BIG :: Errno
e2BIG = Errno cErrno2BIG

-- | The errno value for a file that has a wrong format for execution.
eNOEXEC :: Errno
eNOEXEC = Errno cErrnoNOEXEC

-- | The errno value for a file descriptor that is not valid.
eBADF :: Errno
eBADF = Errno cErrnoBADF

-- | The errno value for a process that has no child process.
eCHILD :: Errno
eCHILD = Errno cErrnoCHILD

-- | The errno value for a call that would cause a resource deadlock.
eDEADLK :: Errno
eDEADLK = Errno cErrnoDEADLK

-- | The errno value for a call that has no memory available.
eNOMEM :: Errno
eNOMEM = Errno cErrnoNOMEM

-- | The errno value for a call that the file permissions do not allow.
eACCES :: Errno
eACCES = Errno cErrnoACCES

-- | The errno value for an address that is not valid.
eFAULT :: Errno
eFAULT = Errno cErrnoFAULT

-- | The errno value for a call that needs a block device.
eNOTBLK :: Errno
eNOTBLK = Errno cErrnoNOTBLK

-- | The errno value for a resource that is in use.
eBUSY :: Errno
eBUSY = Errno cErrnoBUSY

-- | The errno value for a file that already exists.
eEXIST :: Errno
eEXIST = Errno cErrnoEXIST

-- | The errno value for a link between two different file systems.
eXDEV :: Errno
eXDEV = Errno cErrnoXDEV

-- | The errno value for a device that does not support the operation.
eNODEV :: Errno
eNODEV = Errno cErrnoNODEV

-- | The errno value for a path part that is not a directory.
eNOTDIR :: Errno
eNOTDIR = Errno cErrnoNOTDIR

-- | The errno value for a path that names a directory when the call needs a file.
eISDIR :: Errno
eISDIR = Errno cErrnoISDIR

-- | The errno value for an argument that is not valid.
eINVAL :: Errno
eINVAL = Errno cErrnoINVAL

-- | The errno value for a system that has too many open files.
eNFILE :: Errno
eNFILE = Errno cErrnoNFILE

-- | The errno value for a process that has too many open files.
eMFILE :: Errno
eMFILE = Errno cErrnoMFILE

-- | The errno value for a call that needs a terminal device.
eNOTTY :: Errno
eNOTTY = Errno cErrnoNOTTY

-- | The errno value for a program file that is in use.
eTXTBSY :: Errno
eTXTBSY = Errno cErrnoTXTBSY

-- | The errno value for a file that is too large.
eFBIG :: Errno
eFBIG = Errno cErrnoFBIG

-- | The errno value for a device that has no space left.
eNOSPC :: Errno
eNOSPC = Errno cErrnoNOSPC

-- | The errno value for a seek on a pipe or a socket.
eSPIPE :: Errno
eSPIPE = Errno cErrnoSPIPE

-- | The errno value for a write to a read-only file system.
eROFS :: Errno
eROFS = Errno cErrnoROFS

-- | The errno value for a file that has too many links.
eMLINK :: Errno
eMLINK = Errno cErrnoMLINK

-- | The errno value for a write to a pipe that has no reader.
ePIPE :: Errno
ePIPE = Errno cErrnoPIPE

-- | The errno value for a numeric argument that is out of the domain of the function.
eDOM :: Errno
eDOM = Errno cErrnoDOM

-- | The errno value for a numeric result that is too large.
eRANGE :: Errno
eRANGE = Errno cErrnoRANGE

-- | The errno value for a resource that is not available now, so the caller can try again.
eAGAIN :: Errno
eAGAIN = Errno cErrnoAGAIN

-- | The errno value for an operation that is in progress now.
eINPROGRESS :: Errno
eINPROGRESS = Errno cErrnoINPROGRESS

-- | The errno value for an operation that is already in progress.
eALREADY :: Errno
eALREADY = Errno cErrnoALREADY

-- | The errno value for a socket operation on a file that is not a socket.
eNOTSOCK :: Errno
eNOTSOCK = Errno cErrnoNOTSOCK

-- | The errno value for a call that needs a destination address.
eDESTADDRREQ :: Errno
eDESTADDRREQ = Errno cErrnoDESTADDRREQ

-- | The errno value for a message that is too long.
eMSGSIZE :: Errno
eMSGSIZE = Errno cErrnoMSGSIZE

-- | The errno value for a protocol that has the wrong type for the socket.
ePROTOTYPE :: Errno
ePROTOTYPE = Errno cErrnoPROTOTYPE

-- | The errno value for a protocol option that is not available.
eNOPROTOOPT :: Errno
eNOPROTOOPT = Errno cErrnoNOPROTOOPT

-- | The errno value for a protocol that the system does not support.
ePROTONOSUPPORT :: Errno
ePROTONOSUPPORT = Errno cErrnoPROTONOSUPPORT

-- | The errno value for a socket type that the system does not support.
eSOCKTNOSUPPORT :: Errno
eSOCKTNOSUPPORT = Errno cErrnoSOCKTNOSUPPORT

-- | The errno value for an operation that the system does not support.
eNOTSUP :: Errno
eNOTSUP = Errno cErrnoNOTSUP

-- | The errno value for a protocol family that the system does not support.
ePFNOSUPPORT :: Errno
ePFNOSUPPORT = Errno cErrnoPFNOSUPPORT

-- | The errno value for an address family that the system does not support.
eAFNOSUPPORT :: Errno
eAFNOSUPPORT = Errno cErrnoAFNOSUPPORT

-- | The errno value for an address that is already in use.
eADDRINUSE :: Errno
eADDRINUSE = Errno cErrnoADDRINUSE

-- | The errno value for an address that the system cannot assign.
eADDRNOTAVAIL :: Errno
eADDRNOTAVAIL = Errno cErrnoADDRNOTAVAIL

-- | The errno value for a network that is down.
eNETDOWN :: Errno
eNETDOWN = Errno cErrnoNETDOWN

-- | The errno value for a network that the system cannot reach.
eNETUNREACH :: Errno
eNETUNREACH = Errno cErrnoNETUNREACH

-- | The errno value for a connection that the network reset.
eNETRESET :: Errno
eNETRESET = Errno cErrnoNETRESET

-- | The errno value for a connection that the software aborted.
eCONNABORTED :: Errno
eCONNABORTED = Errno cErrnoCONNABORTED

-- | The errno value for a connection that the other side reset.
eCONNRESET :: Errno
eCONNRESET = Errno cErrnoCONNRESET

-- | The errno value for a call that has no buffer space available.
eNOBUFS :: Errno
eNOBUFS = Errno cErrnoNOBUFS

-- | The errno value for a socket that is already connected.
eISCONN :: Errno
eISCONN = Errno cErrnoISCONN

-- | The errno value for a socket that is not connected.
eNOTCONN :: Errno
eNOTCONN = Errno cErrnoNOTCONN

-- | The errno value for a send on a socket that is shut down.
eSHUTDOWN :: Errno
eSHUTDOWN = Errno cErrnoSHUTDOWN

-- | The errno value for a call that has too many references.
eTOOMANYREFS :: Errno
eTOOMANYREFS = Errno cErrnoTOOMANYREFS

-- | The errno value for an operation that timed out.
eTIMEDOUT :: Errno
eTIMEDOUT = Errno cErrnoTIMEDOUT

-- | The errno value for a connection that the other side refused.
eCONNREFUSED :: Errno
eCONNREFUSED = Errno cErrnoCONNREFUSED

-- | The errno value for a path that has too many levels of symbolic links.
eLOOP :: Errno
eLOOP = Errno cErrnoLOOP

-- | The errno value for a file name that is too long.
eNAMETOOLONG :: Errno
eNAMETOOLONG = Errno cErrnoNAMETOOLONG

-- | The errno value for a host that is down.
eHOSTDOWN :: Errno
eHOSTDOWN = Errno cErrnoHOSTDOWN

-- | The errno value for a host that the system cannot reach.
eHOSTUNREACH :: Errno
eHOSTUNREACH = Errno cErrnoHOSTUNREACH

-- | The errno value for a directory that is not empty.
eNOTEMPTY :: Errno
eNOTEMPTY = Errno cErrnoNOTEMPTY

-- | The errno value for a system that has too many processes.
ePROCLIM :: Errno
ePROCLIM = Errno cErrnoPROCLIM

-- | The errno value for a system that has too many users.
eUSERS :: Errno
eUSERS = Errno cErrnoUSERS

-- | The errno value for a disk quota that the call exceeded.
eDQUOT :: Errno
eDQUOT = Errno cErrnoDQUOT

-- | The errno value for a stale file handle of a network file system.
eSTALE :: Errno
eSTALE = Errno cErrnoSTALE

-- | The errno value for a path that has too many levels of remote file systems.
eREMOTE :: Errno
eREMOTE = Errno cErrnoREMOTE

-- | The errno value for a remote procedure call structure that is not valid.
eBADRPC :: Errno
eBADRPC = Errno cErrnoBADRPC

-- | The errno value for a remote procedure call version that is wrong.
eRPCMISMATCH :: Errno
eRPCMISMATCH = Errno cErrnoRPCMISMATCH

-- | The errno value for a remote procedure call program that is not available.
ePROGUNAVAIL :: Errno
ePROGUNAVAIL = Errno cErrnoPROGUNAVAIL

-- | The errno value for a remote procedure call program version that is wrong.
ePROGMISMATCH :: Errno
ePROGMISMATCH = Errno cErrnoPROGMISMATCH

-- | The errno value for a procedure that the remote program does not have.
ePROCUNAVAIL :: Errno
ePROCUNAVAIL = Errno cErrnoPROCUNAVAIL

-- | The errno value for a call that has no locks available.
eNOLCK :: Errno
eNOLCK = Errno cErrnoNOLCK

-- | The errno value for a function that the system does not implement.
eNOSYS :: Errno
eNOSYS = Errno cErrnoNOSYS

-- | The errno value for a file that has an inappropriate type or format.
eFTYPE :: Errno
eFTYPE = Errno cErrnoFTYPE

-- | The errno value for an identifier that the system removed.
eIDRM :: Errno
eIDRM = Errno cErrnoIDRM

-- | The errno value for a message of the wanted type that is not available.
eNOMSG :: Errno
eNOMSG = Errno cErrnoNOMSG

-- | The errno value for an operation that the socket does not support.
eOPNOTSUPP :: Errno
eOPNOTSUPP = Errno cErrnoOPNOTSUPP

-- | The errno value for a byte sequence that is not valid.
eILSEQ :: Errno
eILSEQ = Errno cErrnoILSEQ

-- | The errno value for a message that is not valid.
eBADMSG :: Errno
eBADMSG = Errno cErrnoBADMSG

-- | The errno value for a multihop attempt.
eMULTIHOP :: Errno
eMULTIHOP = Errno cErrnoMULTIHOP

-- | The errno value for a call that has no message available.
eNODATA :: Errno
eNODATA = Errno cErrnoNODATA

-- | The errno value for a link that the system severed.
eNOLINK :: Errno
eNOLINK = Errno cErrnoNOLINK

-- | The errno value for a call that has no STREAM resources available.
eNOSR :: Errno
eNOSR = Errno cErrnoNOSR

-- | The errno value for a file that is not a STREAM.
eNOSTR :: Errno
eNOSTR = Errno cErrnoNOSTR

-- | The errno value for a protocol error.
ePROTO :: Errno
ePROTO = Errno cErrnoPROTO

-- | The errno value for a STREAM ioctl call that timed out.
eTIME :: Errno
eTIME = Errno cErrnoTIME

-- | The errno value for an advertise error.
eADV :: Errno
eADV = Errno cErrnoADV

-- | The errno value for a communication error on send.
eCOMM :: Errno
eCOMM = Errno cErrnoCOMM

-- | The errno value for a mount of a dirty file system.
eDIRTY :: Errno
eDIRTY = Errno cErrnoDIRTY

-- | The errno value for a machine that is not on the network.
eNONET :: Errno
eNONET = Errno cErrnoNONET

-- | The errno value for a remote address that changed.
eREMCHG :: Errno
eREMCHG = Errno cErrnoREMCHG

-- | The errno value for an object that is remote.
eRREMOTE :: Errno
eRREMOTE = Errno cErrnoRREMOTE

-- | The errno value for an srmount error.
eSRMNT :: Errno
eSRMNT = Errno cErrnoSRMNT

-- | The errno value for a call that would block.
eWOULDBLOCK :: Errno
eWOULDBLOCK = Errno cErrnoWOULDBLOCK

-- | Test if an error number is valid on this platform.
-- The value -1 stands for an error that the platform does not have.
-- This function returns 'False' for that value.
isValidErrno :: Errno -> Bool
isValidErrno (Errno value) = value /= negate 1

-- | The IO error for an error number. The description is the C library
-- text for the error number.
errnoToIOError :: String -> Errno -> Maybe Handle -> Maybe String -> IOError
errnoToIOError location errno@(Errno code) handle name =
  case errnoDetails errno of
    (errorType, description) -> IOError handle errorType location description (Just code) name

-- | An error the C library of the target does not have is @-1@, which no
-- operation reports, so the unsupported constants are ruled out before the
-- comparisons below could confuse one of them with another.
errnoDetails :: Errno -> (IOErrorType, String)
errnoDetails errno@(Errno code)
  | not (isValidErrno errno) = unknown
  | errno == ePERM = (PermissionDenied, "Operation not permitted")
  | errno == eNOENT = (NoSuchThing, "No such file or directory")
  | errno == eSRCH = (NoSuchThing, "No such process")
  | errno == eINTR = (Interrupted, "Interrupted system call")
  | errno == eIO = (HardwareFault, "Input/output error")
  | errno == eNXIO = (NoSuchThing, "Device not configured")
  | errno == e2BIG = (ResourceExhausted, "Argument list too long")
  | errno == eNOEXEC = (InvalidArgument, "Exec format error")
  | errno == eBADF = (InvalidArgument, "Bad file descriptor")
  | errno == eCHILD = (NoSuchThing, "No child processes")
  | errno == eDEADLK = (ResourceBusy, "Resource deadlock avoided")
  | errno == eNOMEM = (ResourceExhausted, "Cannot allocate memory")
  | errno == eACCES = (PermissionDenied, "Permission denied")
  | errno == eFAULT = (OtherError, "Bad address")
  | errno == eNOTBLK = (InvalidArgument, "Block device required")
  | errno == eBUSY = (ResourceBusy, "Resource busy")
  | errno == eEXIST = (AlreadyExists, "File exists")
  | errno == eXDEV = (UnsupportedOperation, "Cross-device link")
  | errno == eNODEV = (UnsupportedOperation, "Operation not supported by device")
  | errno == eNOTDIR = (InappropriateType, "Not a directory")
  | errno == eISDIR = (InappropriateType, "Is a directory")
  | errno == eINVAL = (InvalidArgument, "Invalid argument")
  | errno == eNFILE = (ResourceExhausted, "Too many open files in system")
  | errno == eMFILE = (ResourceExhausted, "Too many open files")
  | errno == eNOTTY = (IllegalOperation, "Inappropriate ioctl for device")
  | errno == eTXTBSY = (ResourceBusy, "Text file busy")
  | errno == eFBIG = (PermissionDenied, "File too large")
  | errno == eNOSPC = (ResourceExhausted, "No space left on device")
  | errno == eSPIPE = (UnsupportedOperation, "Illegal seek")
  | errno == eROFS = (PermissionDenied, "Read-only file system")
  | errno == eMLINK = (ResourceExhausted, "Too many links")
  | errno == ePIPE = (ResourceVanished, "Broken pipe")
  | errno == eDOM = (InvalidArgument, "Numerical argument out of domain")
  | errno == eRANGE = (UnsupportedOperation, "Result too large")
  | errno == eAGAIN = (ResourceExhausted, "Resource temporarily unavailable")
  | errno == eINPROGRESS = (AlreadyExists, "Operation now in progress")
  | errno == eALREADY = (AlreadyExists, "Operation already in progress")
  | errno == eNOTSOCK = (InvalidArgument, "Socket operation on non-socket")
  | errno == eDESTADDRREQ = (InvalidArgument, "Destination address required")
  | errno == eMSGSIZE = (ResourceExhausted, "Message too long")
  | errno == ePROTOTYPE = (ProtocolError, "Protocol wrong type for socket")
  | errno == eNOPROTOOPT = (UnsupportedOperation, "Protocol not available")
  | errno == ePROTONOSUPPORT = (ProtocolError, "Protocol not supported")
  | errno == eSOCKTNOSUPPORT = (UnsupportedOperation, "Socket type not supported")
  | errno == eNOTSUP = (UnsupportedOperation, "Operation not supported")
  | errno == ePFNOSUPPORT = (UnsupportedOperation, "Protocol family not supported")
  | errno == eAFNOSUPPORT = (UnsupportedOperation, "Address family not supported by protocol family")
  | errno == eADDRINUSE = (ResourceBusy, "Address already in use")
  | errno == eADDRNOTAVAIL = (UnsupportedOperation, "Can't assign requested address")
  | errno == eNETDOWN = (ResourceVanished, "Network is down")
  | errno == eNETUNREACH = (NoSuchThing, "Network is unreachable")
  | errno == eNETRESET = (ResourceVanished, "Network dropped connection on reset")
  | errno == eCONNABORTED = (OtherError, "Software caused connection abort")
  | errno == eCONNRESET = (ResourceVanished, "Connection reset by peer")
  | errno == eNOBUFS = (ResourceExhausted, "No buffer space available")
  | errno == eISCONN = (AlreadyExists, "Socket is already connected")
  | errno == eNOTCONN = (InvalidArgument, "Socket is not connected")
  | errno == eSHUTDOWN = (IllegalOperation, "Can't send after socket shutdown")
  | errno == eTOOMANYREFS = (ResourceExhausted, "Too many references: can't splice")
  | errno == eTIMEDOUT = (TimeExpired, "Operation timed out")
  | errno == eCONNREFUSED = (NoSuchThing, "Connection refused")
  | errno == eLOOP = (InvalidArgument, "Too many levels of symbolic links")
  | errno == eNAMETOOLONG = (InvalidArgument, "File name too long")
  | errno == eHOSTDOWN = (NoSuchThing, "Host is down")
  | errno == eHOSTUNREACH = (NoSuchThing, "No route to host")
  | errno == eNOTEMPTY = (UnsatisfiedConstraints, "Directory not empty")
  | errno == ePROCLIM = (PermissionDenied, "Too many processes")
  | errno == eUSERS = (ResourceExhausted, "Too many users")
  | errno == eDQUOT = (PermissionDenied, "Disc quota exceeded")
  | errno == eSTALE = (ResourceVanished, "Stale NFS file handle")
  | errno == eREMOTE = (IllegalOperation, "Too many levels of remote in path")
  | errno == eBADRPC = (OtherError, "RPC struct is bad")
  | errno == eRPCMISMATCH = (ProtocolError, "RPC version wrong")
  | errno == ePROGUNAVAIL = (UnsupportedOperation, "RPC program not available")
  | errno == ePROGMISMATCH = (ProtocolError, "Program version wrong")
  | errno == ePROCUNAVAIL = (UnsupportedOperation, "Bad procedure for program")
  | errno == eNOLCK = (ResourceExhausted, "No locks available")
  | errno == eNOSYS = (UnsupportedOperation, "Function not implemented")
  | errno == eFTYPE = (InappropriateType, "Inappropriate file type or format")
  | errno == eIDRM = (ResourceVanished, "Identifier removed")
  | errno == eNOMSG = (NoSuchThing, "No message of desired type")
  | errno == eOPNOTSUPP = (UnsupportedOperation, "Operation not supported")
  | errno == eILSEQ = (InvalidArgument, "Illegal byte sequence")
  | errno == eBADMSG = (InappropriateType, "Bad message")
  | errno == eMULTIHOP = (UnsupportedOperation, "Multihop attempted")
  | errno == eNODATA = (NoSuchThing, "No message available")
  | errno == eNOLINK = (ResourceVanished, "Link has been severed")
  | errno == eNOSR = (ResourceExhausted, "No STREAM resources")
  | errno == eNOSTR = (InvalidArgument, "Not a STREAM")
  | errno == ePROTO = (ProtocolError, "Protocol error")
  | errno == eTIME = (TimeExpired, "STREAM ioctl timeout")
  | errno == eADV = (OtherError, "Advertise error")
  | errno == eCOMM = (ResourceVanished, "Communication error on send")
  | errno == eDIRTY = (UnsatisfiedConstraints, "Mounting a dirty file system")
  | errno == eNONET = (NoSuchThing, "Machine is not on the network")
  | errno == eREMCHG = (ResourceVanished, "Remote address changed")
  | errno == eRREMOTE = (IllegalOperation, "Object is remote")
  | errno == eSRMNT = (UnsatisfiedConstraints, "Srmount error")
  | errno == eWOULDBLOCK = (OtherError, "Operation would block")
  | otherwise = unknown
  where
    otherwise = True
    unknown = (OtherError, "errno " ++ show (fromIntegral code :: Int))

foreign import ccall unsafe "aihc_errno_get"
  errnoGet :: IO Int

foreign import ccall unsafe "aihc_errno_set"
  errnoSet :: Int -> IO Int

-- | The current value of @errno@.
getErrno :: IO Errno
getErrno = errnoGet >>= \value -> pure (Errno (fromIntegral value))

-- | Set @errno@ back to zero.
resetErrno :: IO ()
resetErrno = errnoSet 0 >> pure ()

-- | Throw the IO error that the current @errno@ denotes.
throwErrno :: String -> IO a
throwErrno location =
  getErrno >>= \errno -> ioError (errnoToIOError location errno Nothing Nothing)

-- | Run an action and throw when its result denotes an error.
throwErrnoIf :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIf failed location action =
  action >>= \result ->
    if failed result then throwErrno location else pure result

-- | 'throwErrnoIf' discarding the result.
throwErrnoIf_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIf_ failed location action =
  throwErrnoIf failed location action >> pure ()

-- | 'throwErrnoIf' that runs the action again when it was interrupted.
throwErrnoIfRetry :: (a -> Bool) -> String -> IO a -> IO a
throwErrnoIfRetry failed location action = retry
  where
    retry =
      action >>= \result ->
        if failed result
          then
            getErrno >>= \errno ->
              if errno == eINTR then retry else throwErrno location
          else pure result

-- | 'throwErrnoIfRetry' discarding the result.
throwErrnoIfRetry_ :: (a -> Bool) -> String -> IO a -> IO ()
throwErrnoIfRetry_ failed location action =
  throwErrnoIfRetry failed location action >> pure ()

-- | Throw when the action returns @-1@, the usual C failure result.
throwErrnoIfMinus1 :: (Eq a, Num a) => String -> IO a -> IO a
throwErrnoIfMinus1 = throwErrnoIf (\result -> result == negate 1)

-- | 'throwErrnoIfMinus1' discarding the result.
throwErrnoIfMinus1_ :: (Eq a, Num a) => String -> IO a -> IO ()
throwErrnoIfMinus1_ = throwErrnoIf_ (\result -> result == negate 1)

-- | 'throwErrnoIfMinus1' that runs the action again when it was interrupted.
throwErrnoIfMinus1Retry :: (Eq a, Num a) => String -> IO a -> IO a
throwErrnoIfMinus1Retry = throwErrnoIfRetry (\result -> result == negate 1)

-- | 'throwErrnoIfMinus1Retry' discarding the result.
throwErrnoIfMinus1Retry_ :: (Eq a, Num a) => String -> IO a -> IO ()
throwErrnoIfMinus1Retry_ = throwErrnoIfRetry_ (\result -> result == negate 1)

-- | 'throwErrnoIfRetry' that runs a second action before it tries again
-- when the first action would block.
--
-- The second action usually waits until the descriptor is ready, for
-- example with 'GHC.Conc.threadWaitRead'.
throwErrnoIfRetryMayBlock :: (a -> Bool) -> String -> IO a -> IO b -> IO a
throwErrnoIfRetryMayBlock failed location action onBlock = retry
  where
    retry =
      action >>= \result ->
        if failed result
          then
            getErrno >>= \errno ->
              if errno == eINTR
                then retry
                else
                  if errno == eWOULDBLOCK || errno == eAGAIN
                    then onBlock >> retry
                    else throwErrno location
          else pure result

-- | 'throwErrnoIfRetryMayBlock' discarding the result.
throwErrnoIfRetryMayBlock_ :: (a -> Bool) -> String -> IO a -> IO b -> IO ()
throwErrnoIfRetryMayBlock_ failed location action onBlock =
  throwErrnoIfRetryMayBlock failed location action onBlock >> pure ()

-- | 'throwErrnoIfMinus1Retry' that runs a second action before it tries
-- again when the first action would block.
throwErrnoIfMinus1RetryMayBlock :: (Eq a, Num a) => String -> IO a -> IO b -> IO a
throwErrnoIfMinus1RetryMayBlock = throwErrnoIfRetryMayBlock (\result -> result == negate 1)

-- | 'throwErrnoIfMinus1RetryMayBlock' discarding the result.
throwErrnoIfMinus1RetryMayBlock_ :: (Eq a, Num a) => String -> IO a -> IO b -> IO ()
throwErrnoIfMinus1RetryMayBlock_ = throwErrnoIfRetryMayBlock_ (\result -> result == negate 1)

-- | Throw when the action returns a null pointer.
throwErrnoIfNull :: String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoIfNull = throwErrnoIf (== nullPtr)

-- | 'throwErrnoIfNull' that runs the action again when it was interrupted.
throwErrnoIfNullRetry :: String -> IO (Ptr a) -> IO (Ptr a)
throwErrnoIfNullRetry = throwErrnoIfRetry (== nullPtr)

-- | Throw when the action returns a null pointer. Run the block action
-- and try again when the action would block.
throwErrnoIfNullRetryMayBlock :: String -> IO (Ptr a) -> IO b -> IO (Ptr a)
throwErrnoIfNullRetryMayBlock = throwErrnoIfRetryMayBlock (== nullPtr)

-- | 'throwErrno' naming the file the operation was working on.
throwErrnoPath :: String -> FilePath -> IO a
throwErrnoPath location path =
  getErrno >>= \errno -> ioError (errnoToIOError location errno Nothing (Just path))

-- | 'throwErrnoIf' naming the file the operation was working on.
throwErrnoPathIf :: (a -> Bool) -> String -> FilePath -> IO a -> IO a
throwErrnoPathIf failed location path action =
  action >>= \result ->
    if failed result then throwErrnoPath location path else pure result

-- | 'throwErrnoPathIf' discarding the result.
throwErrnoPathIf_ :: (a -> Bool) -> String -> FilePath -> IO a -> IO ()
throwErrnoPathIf_ failed location path action =
  throwErrnoPathIf failed location path action >> pure ()

-- | 'throwErrnoPathIf' for an action that returns a null pointer.
throwErrnoPathIfNull :: String -> FilePath -> IO (Ptr a) -> IO (Ptr a)
throwErrnoPathIfNull = throwErrnoPathIf (== nullPtr)

-- | 'throwErrnoPathIf' for an action that returns @-1@.
throwErrnoPathIfMinus1 :: (Eq a, Num a) => String -> FilePath -> IO a -> IO a
throwErrnoPathIfMinus1 = throwErrnoPathIf (\result -> result == negate 1)

-- | 'throwErrnoPathIfMinus1' discarding the result.
throwErrnoPathIfMinus1_ :: (Eq a, Num a) => String -> FilePath -> IO a -> IO ()
throwErrnoPathIfMinus1_ = throwErrnoPathIf_ (\result -> result == negate 1)
