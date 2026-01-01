{-# LANGUAGE FieldSelectors #-}

module Nemu.Cpu where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State (StateT)
import Control.Monad.Trans.State qualified as StateT
import Data.Bits (Bits ((.&.), (.|.)), shiftL, (.^.))
import Data.Bits qualified as Bits
import Data.Functor ((<&>))
import Data.Int (Int8)
import Data.Word (Word16, Word8)

data CpuState = CpuState
  { a :: Word8,
    x :: Word8,
    y :: Word8,
    pc :: Word16,
    sp :: Word8,
    p :: Word8
  }
  deriving (Show)

newCpuState :: CpuState
newCpuState = CpuState {a = 0, x = 0, y = 0, pc = 0, sp = 0xFD, p = 0b00100100}

data CpuAddr
  = CpuAddrA
  | CpuAddrMem Word16
  | CpuAddrMemPC Word16
  | CpuAddrRel Int8

data AddrMode
  = AddrModeAcc
  | AddrModeImm
  | AddrModeZp0
  | AddrModeZpX
  | AddrModeZpY
  | AddrModeRel
  | AddrModeAbs
  | AddrModeAbX
  | AddrModeAbY
  | AddrModeInd
  | AddrModeIdX
  | AddrModeIdY

class (Monad m) => CpuMemory m where
  memRead8 :: Word16 -> m Word8
  memWrite8 :: Word16 -> Word8 -> m ()

type Cpu = StateT CpuState

getA :: (CpuMemory m) => Cpu m Word8
getA = StateT.gets a

setA :: (CpuMemory m) => Word8 -> Cpu m ()
setA v = StateT.modify (\s -> s {a = v})

getX :: (CpuMemory m) => Cpu m Word8
getX = StateT.gets x

setX :: (CpuMemory m) => Word8 -> Cpu m ()
setX v = StateT.modify (\s -> s {x = v})

getY :: (CpuMemory m) => Cpu m Word8
getY = StateT.gets y

setY :: (CpuMemory m) => Word8 -> Cpu m ()
setY v = StateT.modify (\s -> s {y = v})

getPC :: (CpuMemory m) => Cpu m Word16
getPC = StateT.gets pc

setPC :: (CpuMemory m) => Word16 -> Cpu m ()
setPC v = StateT.modify (\s -> s {pc = v})

getSP :: (CpuMemory m) => Cpu m Word8
getSP = StateT.gets sp

setSP :: (CpuMemory m) => Word8 -> Cpu m ()
setSP v = StateT.modify (\s -> s {sp = v})

getP :: (CpuMemory m) => Cpu m Word8
getP = StateT.gets p

setP :: (CpuMemory m) => Word8 -> Cpu m ()
setP v = StateT.modify (\s -> s {p = v})

getCarry :: (CpuMemory m) => Cpu m Bool
getCarry = do
  p <- getP
  return (p .&. 0x01 == 1)

setCarry :: (CpuMemory m) => Bool -> Cpu m ()
setCarry v = do
  p <- getP
  if v
    then
      setP p .|. 0x01
    else setP p .&. Bits.complement 0x01

setOverflow :: (CpuMemory m) => Bool -> Cpu m ()
setOverflow = undefined

cpuFetch8 :: (CpuMemory m) => Cpu m Word8
cpuFetch8 = do
  pc <- getPC
  val <- lift $ memRead8 pc
  setPC (pc + 1)
  return val

cpuFetch16 :: (CpuMemory m) => Cpu m Word16
cpuFetch16 = do
  pc <- getPC
  l :: Word16 <- lift (memRead8 pc <&> fromIntegral)
  r :: Word16 <- lift (memRead8 (pc + 1) <&> fromIntegral)
  setPC (pc + 2)
  return (l + (r `shiftL` 8))

type Op m = CpuAddr -> Bool -> Cpu m Int

tickCPU :: (CpuMemory m) => Cpu m Int
tickCPU = do
  opcode <- cpuFetch8
  let (op, addrMode, cycles, pcAdd) = getOp opcode

  opCycles <- op addrMode pcAdd
  return (cycles + opCycles)

getOp :: (CpuMemory m) => Word8 -> (Op m, AddrMode, Int, Bool)
getOp opcode = case opcode of
  0x00 -> error ""
  0x01 -> error ""
  0x02 -> error ""
  0x03 -> error ""
  0x04 -> error ""
  0x05 -> error ""
  0x06 -> error ""
  0x07 -> error ""
  0x08 -> error ""
  0x09 -> error ""
  0x0a -> error ""
  0x0b -> error ""
  0x0c -> error ""
  0x0d -> error ""
  0x0e -> error ""
  0x0f -> error ""
  0x10 -> error ""
  0x11 -> error ""
  0x12 -> error ""
  0x13 -> error ""
  0x14 -> error ""
  0x15 -> error ""
  0x16 -> error ""
  0x17 -> error ""
  0x18 -> error ""
  0x19 -> error ""
  0x1a -> error ""
  0x1b -> error ""
  0x1c -> error ""
  0x1d -> error ""
  0x1e -> error ""
  0x1f -> error ""
  0x20 -> error ""
  0x21 -> error ""
  0x22 -> error ""
  0x23 -> error ""
  0x24 -> error ""
  0x25 -> error ""
  0x26 -> error ""
  0x27 -> error ""
  0x28 -> error ""
  0x29 -> error ""
  0x2a -> error ""
  0x2b -> error ""
  0x2c -> error ""
  0x2d -> error ""
  0x2e -> error ""
  0x2f -> error ""
  0x30 -> error ""
  0x31 -> error ""
  0x32 -> error ""
  0x33 -> error ""
  0x34 -> error ""
  0x35 -> error ""
  0x36 -> error ""
  0x37 -> error ""
  0x38 -> error ""
  0x39 -> error ""
  0x3a -> error ""
  0x3b -> error ""
  0x3c -> error ""
  0x3d -> error ""
  0x3e -> error ""
  0x3f -> error ""
  0x40 -> error ""
  0x41 -> error ""
  0x42 -> error ""
  0x43 -> error ""
  0x44 -> error ""
  0x45 -> error ""
  0x46 -> error ""
  0x47 -> error ""
  0x48 -> error ""
  0x49 -> error ""
  0x4a -> error ""
  0x4b -> error ""
  0x4c -> error ""
  0x4d -> error ""
  0x4e -> error ""
  0x4f -> error ""
  0x50 -> error ""
  0x51 -> error ""
  0x52 -> error ""
  0x53 -> error ""
  0x54 -> error ""
  0x55 -> error ""
  0x56 -> error ""
  0x57 -> error ""
  0x58 -> error ""
  0x59 -> error ""
  0x5a -> error ""
  0x5b -> error ""
  0x5c -> error ""
  0x5d -> error ""
  0x5e -> error ""
  0x5f -> error ""
  0x60 -> error ""
  0x61 -> error ""
  0x62 -> error ""
  0x63 -> error ""
  0x64 -> error ""
  0x65 -> error ""
  0x66 -> error ""
  0x67 -> error ""
  0x68 -> error ""
  0x69 -> error ""
  0x6a -> error ""
  0x6b -> error ""
  0x6c -> error ""
  0x6d -> error ""
  0x6e -> error ""
  0x6f -> error ""
  0x70 -> error ""
  0x71 -> error ""
  0x72 -> error ""
  0x73 -> error ""
  0x74 -> error ""
  0x75 -> error ""
  0x76 -> error ""
  0x77 -> error ""
  0x78 -> error ""
  0x79 -> error ""
  0x7a -> error ""
  0x7b -> error ""
  0x7c -> error ""
  0x7d -> error ""
  0x7e -> error ""
  0x7f -> error ""
  0x80 -> error ""
  0x81 -> error ""
  0x82 -> error ""
  0x83 -> error ""
  0x84 -> error ""
  0x85 -> error ""
  0x86 -> error ""
  0x87 -> error ""
  0x88 -> error ""
  0x89 -> error ""
  0x8a -> error ""
  0x8b -> error ""
  0x8c -> error ""
  0x8d -> error ""
  0x8e -> error ""
  0x8f -> error ""
  0x90 -> error ""
  0x91 -> error ""
  0x92 -> error ""
  0x93 -> error ""
  0x94 -> error ""
  0x95 -> error ""
  0x96 -> error ""
  0x97 -> error ""
  0x98 -> error ""
  0x99 -> error ""
  0x9a -> error ""
  0x9b -> error ""
  0x9c -> error ""
  0x9d -> error ""
  0x9e -> error ""
  0x9f -> error ""
  0xa0 -> error ""
  0xa1 -> error ""
  0xa2 -> error ""
  0xa3 -> error ""
  0xa4 -> error ""
  0xa5 -> error ""
  0xa6 -> error ""
  0xa7 -> error ""
  0xa8 -> error ""
  0xa9 -> error ""
  0xaa -> error ""
  0xab -> error ""
  0xac -> error ""
  0xad -> error ""
  0xae -> error ""
  0xaf -> error ""
  0xb0 -> error ""
  0xb1 -> error ""
  0xb2 -> error ""
  0xb3 -> error ""
  0xb4 -> error ""
  0xb5 -> error ""
  0xb6 -> error ""
  0xb7 -> error ""
  0xb8 -> error ""
  0xb9 -> error ""
  0xba -> error ""
  0xbb -> error ""
  0xbc -> error ""
  0xbd -> error ""
  0xbe -> error ""
  0xbf -> error ""
  0xc0 -> error ""
  0xc1 -> error ""
  0xc2 -> error ""
  0xc3 -> error ""
  0xc4 -> error ""
  0xc5 -> error ""
  0xc6 -> error ""
  0xc7 -> error ""
  0xc8 -> error ""
  0xc9 -> error ""
  0xca -> error ""
  0xcb -> error ""
  0xcc -> error ""
  0xcd -> error ""
  0xce -> error ""
  0xcf -> error ""
  0xd0 -> error ""
  0xd1 -> error ""
  0xd2 -> error ""
  0xd3 -> error ""
  0xd4 -> error ""
  0xd5 -> error ""
  0xd6 -> error ""
  0xd7 -> error ""
  0xd8 -> error ""
  0xd9 -> error ""
  0xda -> error ""
  0xdb -> error ""
  0xdc -> error ""
  0xdd -> error ""
  0xde -> error ""
  0xdf -> error ""
  0xe0 -> error ""
  0xe1 -> error ""
  0xe2 -> error ""
  0xe3 -> error ""
  0xe4 -> error ""
  0xe5 -> error ""
  0xe6 -> error ""
  0xe7 -> error ""
  0xe8 -> error ""
  0xe9 -> error ""
  0xea -> error ""
  0xeb -> error ""
  0xec -> error ""
  0xed -> error ""
  0xee -> error ""
  0xef -> error ""
  0xf0 -> error ""
  0xf1 -> error ""
  0xf2 -> error ""
  0xf3 -> error ""
  0xf4 -> error ""
  0xf5 -> error ""
  0xf6 -> error ""
  0xf7 -> error ""
  0xf8 -> error ""
  0xf9 -> error ""
  0xfa -> error ""
  0xfb -> error ""
  0xfc -> error ""
  0xfd -> error ""
  0xfe -> error ""
  0xff -> error ""
  _ -> undefined

cpuRead :: (CpuMemory m) => CpuAddr -> Cpu m Word8
cpuRead addr = case addr of
  CpuAddrA -> getA
  CpuAddrMem memAddr -> cpuRead8 memAddr
  CpuAddrMemPC memAddr -> cpuRead8 memAddr
  CpuAddrRel _ -> error "relative addresses are only for jumps"

cpuRead8 :: (CpuMemory m) => Word16 -> Cpu m Word8
cpuRead8 addr = lift $ memRead8 addr

cpuRead16PW :: (CpuMemory m) => Word16 -> Cpu m Word16
cpuRead16PW addr = do
  l :: Word16 <- cpuRead8 addr <&> fromIntegral
  let rAddr = ((addr + 1) .&. 0xFF) .|. (addr .&. 0xFF)
  r :: Word16 <- cpuRead8 rAddr <&> fromIntegral
  return (l + (r `shiftL` 8))

cpuReadAddrMode :: (CpuMemory m) => AddrMode -> Bool -> Cpu m CpuAddr
cpuReadAddrMode addrMode pcAdd = do
  pc <- getPC
  x <- getX
  y <- getY

  case addrMode of
    AddrModeAcc -> return CpuAddrA
    AddrModeImm -> do
      setPC (pc + 1)
      return (CpuAddrMem pc)
    AddrModeZp0 -> CpuAddrMem . fromIntegral <$> cpuFetch8
    AddrModeZpX -> do
      addr <- cpuFetch8
      return (CpuAddrMem (fromIntegral (addr + x)))
    AddrModeZpY -> do
      addr <- cpuFetch8
      return (CpuAddrMem (fromIntegral (addr + y)))
    AddrModeRel -> CpuAddrRel . fromIntegral <$> cpuFetch8
    AddrModeAbs -> CpuAddrMem <$> cpuFetch16
    AddrModeAbX -> do
      absAddr <- cpuFetch16
      let a = absAddr + fromIntegral x
      if pcAdd && (a .&. 0xFF < absAddr .&. 0xFF)
        then return (CpuAddrMemPC a)
        else return (CpuAddrMem a)
    AddrModeAbY -> do
      absAddr <- cpuFetch16
      let a = absAddr + fromIntegral y
      if pcAdd && (a .&. 0xFF < absAddr .&. 0xFF)
        then return (CpuAddrMemPC a)
        else return (CpuAddrMem a)
    AddrModeInd -> do
      addrA <- cpuFetch16
      addrB <- cpuRead16PW addrA
      return (CpuAddrMem addrB)
    AddrModeIdX -> do
      readAddr <- cpuFetch8
      let addr :: Word16 = fromIntegral readAddr + fromIntegral x
      return (CpuAddrMem addr)
    AddrModeIdY -> do
      a <- cpuFetch8
      absAddr <- cpuRead16PW (fromIntegral a)
      let b = absAddr + fromIntegral y
      if pcAdd && b .&. 0xFF < absAddr .&. 0xFF
        then return (CpuAddrMemPC b)
        else return (CpuAddrMem b)

updateNegative :: (CpuMemory m) => Word8 -> Cpu m ()
updateNegative v = undefined

updateZero :: (CpuMemory m) => Word8 -> Cpu m ()
updateZero v = undefined

genericBranch :: (CpuMemory m) => Bool -> CpuAddr -> Cpu m Int
genericBranch condition (CpuAddrRel jmp) = do
  if condition
    then do
      relativeJump jmp
      return 1
    else do
      return 0
genericBranch _ _ = undefined

relativeJump :: (CpuMemory m) => Int8 -> Cpu m Int

relativeJump

opAdc :: (CpuMemory m) => Op m
opAdc addr _ = do
  lhs :: Word16 <- fromIntegral <$> getA
  rhs :: Word16 <- fromIntegral <$> cpuRead addr
  carry :: Word16 <- fromIntegral <$> getCarry

  let res = lhs + rhs + carry
  let res8 :: Word8 = fromIntegral res

  setA res8
  updateNegative res8
  updateZero res8
  setOverflow (Bits.complement (lhs .^. rhs) .&. (lhs .^. rhs) .&. 0x80 /= 0)
  setCarry (res > 0xFF)

  return 0

opAnd :: (CpuMemory m) => Op m
opAnd addr _ = do
  a <- getA
  readValue <- cpuRead addr
  let newA = a .&. readValue
  updateZero newA
  updateNegative newA
  return 0

opAsl :: (CpuMemory m) => Op m
opAsl addr addPc = do
  v <- cpuRead addr
  let newV = v `shiftL` 1
  setCarry (v .&. 0x80 /= 0)
  updateZero newV
  updateNegative newV
  return 0

opBcc :: (CpuMemory m) => Op m
opBcc addr addPc = undefined

opBcs :: (CpuMemory m) => Op m
opBcs addr addPc = undefined

opBeq :: (CpuMemory m) => Op m
opBeq addr addPc = undefined

opBit :: (CpuMemory m) => Op m
opBit addr addPc = undefined

opBmi :: (CpuMemory m) => Op m
opBmi addr addPc = undefined

opBne :: (CpuMemory m) => Op m
opBne addr addPc = undefined

opBpl :: (CpuMemory m) => Op m
opBpl addr addPc = undefined

opBrk :: (CpuMemory m) => Op m
opBrk addr addPc = undefined

opBvc :: (CpuMemory m) => Op m
opBvc addr addPc = undefined

opBvs :: (CpuMemory m) => Op m
opBvs addr addPc = undefined

opClc :: (CpuMemory m) => Op m
opClc addr addPc = undefined

opCld :: (CpuMemory m) => Op m
opCld addr addPc = undefined

opCli :: (CpuMemory m) => Op m
opCli addr addPc = undefined

opClv :: (CpuMemory m) => Op m
opClv addr addPc = undefined

opCmp :: (CpuMemory m) => Op m
opCmp addr addPc = undefined

opCpx :: (CpuMemory m) => Op m
opCpx addr addPc = undefined

opCpy :: (CpuMemory m) => Op m
opCpy addr addPc = undefined

opDec :: (CpuMemory m) => Op m
opDec addr addPc = undefined

opDex :: (CpuMemory m) => Op m
opDex addr addPc = undefined

opDey :: (CpuMemory m) => Op m
opDey addr addPc = undefined

opEor :: (CpuMemory m) => Op m
opEor addr addPc = undefined

opInc :: (CpuMemory m) => Op m
opInc addr addPc = undefined

opInx :: (CpuMemory m) => Op m
opInx addr addPc = undefined

opIny :: (CpuMemory m) => Op m
opIny addr addPc = undefined

opJmp :: (CpuMemory m) => Op m
opJmp addr addPc = undefined

opJsr :: (CpuMemory m) => Op m
opJsr addr addPc = undefined

opLda :: (CpuMemory m) => Op m
opLda addr addPc = undefined

opLdx :: (CpuMemory m) => Op m
opLdx addr addPc = undefined

opLdy :: (CpuMemory m) => Op m
opLdy addr addPc = undefined

opLsr :: (CpuMemory m) => Op m
opLsr addr addPc = undefined

opNop :: (CpuMemory m) => Op m
opNop addr addPc = undefined

opOra :: (CpuMemory m) => Op m
opOra addr addPc = undefined

opPha :: (CpuMemory m) => Op m
opPha addr addPc = undefined

opPhp :: (CpuMemory m) => Op m
opPhp addr addPc = undefined

opPla :: (CpuMemory m) => Op m
opPla addr addPc = undefined

opPlp :: (CpuMemory m) => Op m
opPlp addr addPc = undefined

opRol :: (CpuMemory m) => Op m
opRol addr addPc = undefined

opRor :: (CpuMemory m) => Op m
opRor addr addPc = undefined

opRti :: (CpuMemory m) => Op m
opRti addr addPc = undefined

opRts :: (CpuMemory m) => Op m
opRts addr addPc = undefined

opSbc :: (CpuMemory m) => Op m
opSbc addr addPc = undefined

opSec :: (CpuMemory m) => Op m
opSec addr addPc = undefined

opSed :: (CpuMemory m) => Op m
opSed addr addPc = undefined

opSei :: (CpuMemory m) => Op m
opSei addr addPc = undefined

opSta :: (CpuMemory m) => Op m
opSta addr addPc = undefined

opStx :: (CpuMemory m) => Op m
opStx addr addPc = undefined

opSty :: (CpuMemory m) => Op m
opSty addr addPc = undefined

opTax :: (CpuMemory m) => Op m
opTax addr addPc = undefined

opTay :: (CpuMemory m) => Op m
opTay addr addPc = undefined

opTsx :: (CpuMemory m) => Op m
opTsx addr addPc = undefined

opTxa :: (CpuMemory m) => Op m
opTxa addr addPc = undefined

opTxs :: (CpuMemory m) => Op m
opTxs addr addPc = undefined

opTya :: (CpuMemory m) => Op m
opTya addr addPc = undefined

opIllegal :: (CpuMemory m) => Op m
opIllegal addr addPc = return 0

opAhx :: (CpuMemory m) => Op m
opAhx = opIllegal

opAlr :: (CpuMemory m) => Op m
opAlr = opIllegal

opAnc :: (CpuMemory m) => Op m
opAnc = opIllegal

opArr :: (CpuMemory m) => Op m
opArr = opIllegal

opAxs :: (CpuMemory m) => Op m
opAxs = opIllegal

opDcp :: (CpuMemory m) => Op m
opDcp = opIllegal

opKil :: (CpuMemory m) => Op m
opKil = opIllegal

opIsc :: (CpuMemory m) => Op m
opIsc = opIllegal

opLas :: (CpuMemory m) => Op m
opLas = opIllegal

opLax :: (CpuMemory m) => Op m
opLax = opIllegal

opRla :: (CpuMemory m) => Op m
opRla = opIllegal

opRra :: (CpuMemory m) => Op m
opRra = opIllegal

opSax :: (CpuMemory m) => Op m
opSax = opIllegal

opShx :: (CpuMemory m) => Op m
opShx = opIllegal

opShy :: (CpuMemory m) => Op m
opShy = opIllegal

opSlo :: (CpuMemory m) => Op m
opSlo = opIllegal

opSre :: (CpuMemory m) => Op m
opSre = opIllegal

opTAS :: (CpuMemory m) => Op m
opTAS = opIllegal

opXAA :: (CpuMemory m) => Op m
opXAA = opIllegal

-- match opcode
-- --   case 0x00
