---
name: chuan-ban-ve-binh-do
description: "Chuẩn bản vẽ bình đồ hiện trạng từ số liệu RTK của Nguyên — layer, màu, linetype, block, chữ cao độ, mã điểm đo, lệnh lisp tắt. Dùng khi vẽ/nối đường hiện trạng trong AutoCAD."
metadata:
  node_type: memory
  type: project
  originSessionId: 31b6e6bc-710d-4a87-b955-a76fe0949cf1
  modified: 2026-12-08T09:01:09.972Z
---

# Chuẩn bản vẽ bình đồ hiện trạng (RTK → AutoCAD 2021)

Rút ra ngày 2026-12-08 từ bản vẽ mẫu đầy đủ nhất `BD_QH DUONG BUI VIEN.dwg` (thư mục `11.26.2026\KHU QH DUONG BUI VIEN`; AutoCAD mở bản gốc ở `D:\NGUYEN\2026\A THẮNG\BÌNH ĐỒ\...`, thư mục `Desktop\CLAUDE\BÌNH ĐỒ` là bản sao cùng cấu trúc ngày tháng). Trong bản vẽ có sẵn **bảng chú dẫn** tại khoảng X 603120–603240, Y 2302868–2302930: đó là mẫu chuẩn của Nguyên, có thể copy cả bảng sang bản vẽ mới.

**Why:** Nguyên vẽ nhiều bình đồ (Hải Dương, Tiên Lãng, Lưu Khê, An Khánh, Bùi Viện...) theo cùng một hệ layer/lisp; thread vẽ lại hiện trạng cần theo đúng hệ này.
**How to apply:** Khi nối điểm RTK thành đường, đặt nét vào đúng layer + linetype + ltscale dưới đây, chèn block đúng tên/layer, giữ nguyên các chữ điểm đo. Mọi thứ trên đây là đọc từ bản vẽ và lisp; chỗ ghi "(suy luận)" thì cần Nguyên xác nhận.

## 1. Đơn vị, tọa độ, file số liệu
- Đơn vị bản vẽ: **mét**, hệ VN-2000 (X_CAD ≈ 60xxxx, Y_CAD ≈ 23xxxxx).
- CSV từ máy RTK: `STT, X(Bắc), Y(Đông), Z, mã` — ví dụ `1,2299225.480,583846.975,1.561,bd bt`. Khi đưa vào CAD **đảo trục**: X_CAD = cột 3 (Đông), Y_CAD = cột 2 (Bắc) (đúng như lisp VETD).
- Mỗi file CSV được triển điểm ra 1 bản vẽ con (vd `tc1.dwg`, `nh1.dwg`, `an khanh 11.dwg`), rồi gộp vào bản BD_*.dwg; vì vậy layer điểm có hậu tố tên file: `pntno`, `pntnotc1`, `pntnonh2`...

## 2. Nhãn điểm đo (do phần mềm triển điểm tạo, giữ nguyên)
POINT nằm ở layer `0` (Z = cao độ). Mỗi điểm có 3–4 TEXT, style `Standard`, căn trái (left):
| Layer | Nội dung | Cao chữ | Màu | Vị trí so với POINT |
|---|---|---|---|---|
| `pntelev*` | cao độ, 2 số lẻ (vd 1.62) | **0.75** | 8 (xám); **1 (đỏ)** với cao độ nền nhà (mã B#, N, NHA TON) | dx −0.40, dy 0 |
| `pntno*` | số hiệu điểm | 0.14 | ByLayer (3 xanh lá) | dx +0.14, dy 0 |
| `pntdesc*` | mã điểm | 0.14 | ByLayer (1 đỏ) | dx +0.14, dy −0.40 |
| `pntattrs*` | thuộc tính | 0.14 | ByLayer (6) | dx +0.14, dy −0.60 |
Màu layer: pntno 3, pntelev 2, pntdesc 1, pntattrs 6. Số hiệu và mã cao 0.14 nên khi in gần như chỉ còn thấy số cao độ.

## 3. Hệ layer đối tượng đường và địa vật
| Đối tượng | Layer | Màu layer | Linetype / LTSCALE của nét | Lệnh lisp |
|---|---|---|---|---|
| Mép đường nhựa | `mep nhua` | 2 vàng | ACAD_ISO02W100, S 0.1 | VMN |
| Đường bê tông | `duong be tong` | 14 | ACAD_ISO02W100, S 0.2 | VEBT |
| Đường cấp phối | `cap phoi` (lisp VECP đặt `duong cap phoi`) | 46 | ACAD_ISO02W100, S 0.2 | VECP |
| Bó vỉa | `bo via` | 1 đỏ | Continuous; nét mẫu có width 0.05 | VEBV |
| Vỉa hè | `he` | 1 | Continuous | (LA1 → He) |
| Vai đường / bờ (vai) | `vai` | 8 | linetype layer "1" (solid) | VEV |
| Chân taluy | `chan taluy` | 3 | DASHED2, S 0.1 | — |
| Mái taluy (vạch răng lược) | cùng layer với đường đỉnh (thường `vai`) | — | block `TL_<handle>_<ngày>` | TL1 |
| Tường xây | `Tuongxay` | 13 | Continuous | VET |
| Trụ cổng | `Tuongxay` | 13 | polygon vuông | RU / RU1 |
| Rào | `Rao` | 3 | RAO_T_GAI (S 0.25 ở mẫu) | RAO |
| Kè | `Ke` | 62 | Continuous S 0.1 + hatch | VEK |
| Thoát nước, mương, rãnh | `Thoat nuoc` | 5 xanh dương | Continuous S 0.1 (MX) hoặc DASHED2 S 0.1 (MX1); cống D400/D800 dùng linetype D400/D800 | MX, MX1 |
| Nhà | `Nha` | 4 | polyline kín Continuous | DA, NHH |
| Địa vật khác | `DIAVAT` | 1 | Continuous | — |
| Chữ ghi chú (tên đường, loại nhà, sân, đất trống...) | `Text` | 6 | style `vnsl` (vnsimli.shx, width 0.7), **cao 1.05, căn Middle**, xoay theo hướng đường/mương | DA/NHH tự ghi |
Layer phụ: `ga tn` (5), `ga gang` (5), `ga buu dien` (6), `ga cn` (3), `cd` (6), `dct` (6), `tt` (1), `CS1` (7), `cs2`, `dcs`, `bienbao` (1), `cx` (3), `cdua` (3), `CAU`, `CAY` (3), `lua` (3), `mau`, `lau`, `mo` (2), `huong` (4), `cuu hoa`, `GPS`, `km`, `tram bien ap` (13), `QH TEXT` (254, style ARIALB), `KHOANH_TIM_TEXT`, `CAO_DO_AN` (8, chữ cao độ bị ẩn bởi XCD).
Text tiếng Việt dùng **font TCVN3 (vnsimli.shx)**: chuỗi lưu dạng mã TCVN3 (vd "m­¬ng" = mương). Khi ghi chữ mới phải viết bằng mã TCVN3, không dùng Unicode.

## 4. Block ký hiệu (theo bảng chú dẫn)
| Ký hiệu | Block | Layer |
|---|---|---|
| Cột điện / cột đèn + điện | `cd` | `cd` |
| Điện cao thế | `dct` (COTCAOTHE) | `dct` |
| Điện hạ thế / thông tin | `tt` | `tt` |
| Đèn điện | `CS1` (lệnh CS), `cs2` (lệnh CS1) | `CS1` / `CS2` |
| Đèn điện 3, đèn điện 1 | `cs3`, `CS1` | `CS1` |
| Cột đèn chiếu sáng | `dcs` | `dcs` (bản mẫu để ở `Text`) |
| Biển báo | `bb1` (VBB tạo biển vuông/chữ nhật/tròn/tam giác) | `bienbao` |
| Trạm biến áp | `tba` | `tram bien ap` |
| Mốc GPS (kèm tên mốc + cao độ) | `moc` | `GPS` |
| Cây / cây bóng mát / bụi tre / cau / dừa | `cay`, `TREE-F05`, `tre`, `cau`, `dua` | `cx`, `CAY`, `CAU`, `cdua` |
| Lúa / hoa màu / cỏ | `lua`, `mau`, `lau` | `lua`, `mau`, `lau` |
| Mộ | `mo` | `mo` |
| Cứu hỏa | `ch` | `cuu hoa` |
| Cột km | `km` | `km` |
| Hướng dòng chảy | `huong` | `huong` |
| Ga gang | `ga gang` (lệnh GT vẽ trực tiếp) | `ga gang` |
| Ga thoát nước (chữ nhật, hatch ANSI31) | vẽ bằng lệnh GA | `ga tn` |
| Ga bưu điện / viễn thông | GB, GB2, GVT | `ga buu dien` |
| Ga cấp nước | GC | `ga cn` |
| Chùa, nhà thờ, cột cờ, đèn giao thông | `CHÙA`, `NHÀ THỜ`, `BOY CO`, `den2`/`den3` | — |
Tất cả block chèn tỉ lệ 1, góc 0 (RBL để xoay block theo hướng đường).

## 5. Mã điểm đo ngoài thực địa (cột 5 CSV) → đối tượng vẽ
Kiểm chứng bằng cách đối chiếu đỉnh polyline trùng điểm đo trong bản Bùi Viện:
- **Chữ = loại đối tượng, số đi kèm = số thứ tự tuyến** để tách các nét song song cùng loại: `v, v1, v2...` vai; `t, t1...t17` tường; `bt, bt1` hai mép đường BT; `pc, pc1...` (trên layer `bo via`, suy luận: dải phân cách/bó vỉa phân cách).
- Mã số thuần (`1, 2, 3...`) trong bản Bùi Viện nằm trên **mép đường nhựa** (`mep nhua`) và một phần bó vỉa.
- `BD <mã>` = bắt đầu tuyến, `HET <mã>` = hết tuyến (vd `BD V6`... `HET V6`).
- Điểm có 2 mã (`T1 C0.4`, `B2 T8`) = điểm chung của 2 đối tượng, nối vào cả hai tuyến.
- `B#` (b1, b11, b14...) và `N`, `N1`, `NHA TON` = góc nhà → layer `Nha` (số sau B = số hiệu nhà để nối góc). Nhãn chữ trên bản vẽ `B1–B4` = nhà kiên cố 1–4 tầng, `N` = nhà cấp 4, `nhà tôn` (suy luận).
- `C0.4`, `C0.5`, `C0.6` (+ `NGOAI`) đi với tường → trụ cổng/cột tường kích thước 0.4–0.6 m (suy luận, vẽ bằng RU).
- `D0.4`, `D0.8`, `CONG VUONG 80` → cống; `THOAT NUOC`, `THONG THUY` → `Thoat nuoc`; `GA`, `GA1`, `GA2`, `GA TRON` → ga (`ga tn`/`ga gang`).
- `KE` → `Ke`; `HE` → `he`; `RAO TON`, `RAO SAT` → `Rao`; `TC` → tường/cổng; `AO`, `DAU CONG` → `vai`.
- Mã điểm đơn (dùng lisp DV chèn block tự động, block đặt tại điểm text đỏ dịch dx −0.14, dy +0.40): `CD`, `2CD`, `CDCS`/`DCS`, `CS`, `CS1`, `TT`/`CTT`, `DCT`, `BB`, `C`/`CAY`/`CX`, `CAU`, `DUA`, `LUA`, `TBA`, `GPS`/`M` (mốc), `MAU`, `LAU`, `MO`, `HUONG`, `CH`/`PCCC`.
- Mã vùng chỉ để ghi chữ (không nối): `SAN`, `DAT TRONG`, `VUON`, `KHU MO`, `MO`, `TU DIEN`, `NHA KHO`, `CAP DIEN LUC`.

## 6. Lệnh tắt (lisp tự nạp khi mở AutoCAD)
Startup suite (profile mặc định): `D:\NGUYEN\LSP\BINH ĐỒ\KS full option.lsp`, `KS full option11.lsp`, `MDV.lsp`, `VBB.lsp`, `CCD.lsp`, `NSTB.lsp`, và ở Desktop `cd.lsp`, `lh.lsp`, `cnb.lsp`, `dkt.lsp`, `vkt.lsp`, `ctg.lsp`. Bảng nhớ của Nguyên: `D:\NGUYEN\LSP\lệnh.txt`.
- Vẽ nét (bật layer + pline, tự đổi linetype/ltscale): **VET** tường, **VEBV** bó vỉa, **VEV** vai, **VEK** kè, **VEBT** đường BT, **VECP** cấp phối, **VMN** mép nhựa, **MX / MX1** thoát nước liền / nét đứt, **RAO** rào.
- **LA1**: đổi nét đã vẽ sang Nha / Tuong / ThoatNuoc / MepNhua / BT / He / ThoatNuoc2 (kèm màu + linetype đúng chuẩn).
- Vẽ hình: **DA** (nhà 3 điểm + ghi chữ, cao 1.05 vnsl layer TEXT), **NHH** (nhà theo chiều rộng nhập), **RU/RU1** trụ cổng, **CA/CA1** bồn hoa, **GA** hố ga TN, **GT** ga tròn/gang, **GB/GB2/GVT** ga bưu điện/viễn thông, **GC** ga cấp nước.
- Chèn block: **CD1** (cd), **DCT**, **CTT** (tt), **CS**, **CS1**, **CDCS**, **BB**, **CDUA**, **CAU**, **CAY**, **LUA**, **TBA**, **GPS**, **MAU**, **LAU**, **MO1**, **HUONG**, **CHOA**; **VBB** biển báo; **DV** quét các text mã đỏ để chèn block hàng loạt; **RBL** xoay block theo đường; **RLUA** rải 3 hàng lúa dọc polyline (cách 2 m, hàng cách 4.5 m); **RB** rải block so le.
- Taluy: **TL** / **TL1** (chọn đường đỉnh, click phía, nhập bước <1.0>; vạch dài/ngắn xen kẽ, gom thành block TL_*).
- Sửa nét: **NN** (pedit join, fuzz 10), **ADV** thêm đỉnh, **EDV** xóa đỉnh, **LH** lấy layer theo đối tượng.
- Cao độ: **SG** tính cao độ theo chênh Y, **NSTB** trung bình 2 cao độ, **NSBR** nội suy rải cao độ trong ranh, **CAYCD** cấy cao độ, **SCD** sửa cao độ đột biến, **TKCD** min/max, **XCD/HCD/TCD** ẩn/hiện chữ cao độ chồng nhau (layer `CAO_DO_AN`), **KTXT** khoanh tìm text.
- Khác: **VETD** triển file tọa độ (đảo trục), **CCD** chia đoạn, **PC/CNB** copy số tăng dần, **DOCD** tổng chiều dài, **VGT** vạch giảm tốc, **CD** cắt chân dim, **QS** osnap 559, **11–15/21** layiso/layon/layoff/lock/unlock/laydel, **ZA/ZE/ZX** zoom.

## 7. Ghi chú
- Các file `... _Claude noi diem v1–v7.dwg` (8/12/2026) là bản thử nối điểm của Claude, không phải mẫu chuẩn.
- Có file `AN KHANH.kmz` (Google Earth) trong `11.21.2026\AN KHANH`, dùng khi cần đối chiếu hiện trường.
- Xem thêm [[ve-lai-hien-trang-duong]].
