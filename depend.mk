datxAsanC.o: datx.c datx.h metx.h proto.h type.h
datxC.o: datx.c datx.h metx.h proto.h type.h
faceAsanC.o: face.c face.h proto.h
faceC.o: face.c face.h proto.h
faceCpp.o: face.cpp face.h proto.h wrap.h
facer.log: facer.lua facerC facerHs facerLua luax.so
facerC: faceC.o facerC.o protoC.o
facerC.o: face.h facer.c proto.h
facerHs: face.hs faceC.o facer.hs protoC.o
facerLua: facer.lua
fileC: datxC.o faceC.o fileC.o metxC.o protoC.o stlxCpp.o typeC.o
fileC.o: datx.h face.h file.c proto.h stlx.h type.h
filer.log: fileC filer.lua filerLua luax.so type.lua
filerLua: filer.lua
fmtxAsanC.o: fmtx.c
fmtxC.o: fmtx.c
fmty.so: datxC.o faceC.o fmtxC.o fmtyC.o fmtyCpp.o metxC.o protoC.o typeC.o wrapC.o wrapCpp.o
fmtyC.o: fmty.c
fmtyCpp.o: fmty.cpp proto.h wrap.h
fragmentColorG: vulkan.g
fragmentPierceG: vulkan.g
fragmentRelateG: vulkan.g
hole: holeC
holeC: faceC.o holeC.o protoC.o typeC.o
holeC.o: face.h hole.c proto.h type.h
line: lineCpp
lineCpp: faceC.o lineCpp.o protoC.o typeC.o
lineCpp.o: face.h line.cpp proto.h type.h
luax.so: faceC.o faceCpp.o luaxC.o luaxCpp.o protoC.o wrapC.o wrapCpp.o
luaxC.o: face.h luax.c luax.h proto.h
luaxCpp.o: luax.cpp luax.h proto.h wrap.h
metxAsanC.o: metx.c metx.h
metxC.o: metx.c metx.h
planeAsanC.o: datx.h face.h fmtx.h metx.h plane.c plane.h proto.h stlx.h sugx.h type.h
planeC.o: datx.h face.h fmtx.h metx.h plane.c plane.h proto.h stlx.h sugx.h type.h
planer.log: fmty.so fragmentColorG fragmentPierceG fragmentRelateG luax.so planer.lua planer.sh planerC planerLua sugy.so texture.jpg type.lua vertexConstG vertexCoplaneG vertexFetchG vertexFillG vertexVertexG vulkanCpp
planerC: faceC.o planerC.o protoC.o typeC.o
planerC.o: planer.c proto.h type.h
planerLua: planer.lua
planra.log: fragmentColorG fragmentPierceG fragmentRelateG planra.sh planraC texture.jpg vertexConstG vertexCoplaneG vertexFetchG vertexFillG vertexVertexG vulkanCpp
planraC: datxC.o faceC.o fmtxC.o metxC.o planeC.o planraC.o protoC.o stlxCpp.o sugxC.o typeC.o
planraC.o: datx.h face.h luax.h metx.h plane.h planra.c proto.h stlx.h type.h
protoAsanC.o: proto.c proto.h
protoC.o: proto.c proto.h
share: shareC
shareC: datxC.o faceC.o faceCpp.o luaxC.o luaxCpp.o metxC.o protoC.o shareC.o typeC.o wrapC.o wrapCpp.o
shareC.o: datx.h face.h luax.h proto.h share.c type.h
sharer.log: shareC sharer.sh
space: spaceHs
spaceHs: face.hs faceC.o naive.hs protoC.o space.hs type.hs
spacer.log: luax.so spaceHs spacer.lua spacerLua type.lua
spacerLua: spacer.lua
spacra.log: spacraHs
spacraHs: face.hs faceC.o naive.hs protoC.o spacra.hs type.hs
stlxAsanCpp.o: proto.h stlx.cpp stlx.h
stlxCpp.o: proto.h stlx.cpp stlx.h
sugxAsanC.o: proto.h stlx.h sugx.c sugx.h type.h
sugxC.o: proto.h stlx.h sugx.c sugx.h type.h
sugy.so: faceC.o protoC.o stlxCpp.o sugxC.o sugyC.o sugyCpp.o typeC.o wrapC.o wrapCpp.o
sugyC.o: sugy.c
sugyCpp.o: proto.h sugy.cpp wrap.h
type.c: luax.so show.lua type.gen
type.h: luax.so show.lua type.gen
type.hs: luax.so show.lua type.gen
type.lua: luax.so show.lua type.gen
typeAsanC.o: face.h type.c type.h
typeC.o: face.h type.c type.h
typer.c: luax.so show.lua test.lua typer.gen
typer.h: luax.so show.lua test.lua typer.gen
typer.hs: luax.so show.lua test.lua
typer.log: typer.lua typerC typerHs typerLua
typer.lua: luax.so show.lua test.lua typer.gen
typerC: faceC.o protoC.o typerC.o
typerC.o: face.h typer.c typer.h
typerHs: face.hs faceC.o protoC.o typer.gen
typerLua: typer.gen
typra.log: luax.so show.lua test.lua typra.lua typraLua
typraLua: typra.lua
vertexConstG: vulkan.g
vertexCoplaneG: vulkan.g
vertexFetchG: vulkan.g
vertexFillG: vulkan.g
vertexVertexG: vulkan.g
vulkan.log: fragmentColorG fragmentPierceG fragmentRelateG texture.jpg vertexConstG vertexCoplaneG vertexFetchG vertexFillG vertexVertexG vulkanCpp
vulkanAsan.log: fragmentColorG fragmentPierceG fragmentRelateG texture.jpg vertexConstG vertexCoplaneG vertexFetchG vertexFillG vertexVertexG vulkan.asan vulkanAsanCpp
vulkanAsanCpp: datxAsanC.o faceAsanC.o fmtxAsanC.o metxAsanC.o planeAsanC.o protoAsanC.o stlxAsanCpp.o sugxAsanC.o typeAsanC.o vulkanAsanCpp.o
vulkanAsanCpp.o: face.h plane.h proto.h stlx.h type.h vulkan.cpp
vulkanCpp: datxC.o faceC.o fmtxC.o metxC.o planeC.o protoC.o stlxCpp.o sugxC.o typeC.o vulkanCpp.o
vulkanCpp.o: face.h plane.h proto.h stlx.h type.h vulkan.cpp
wrapC.o: proto.h wrap.c
wrapCpp.o: proto.h wrap.cpp wrap.h
