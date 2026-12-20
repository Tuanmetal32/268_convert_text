# 268_convert_font.lsp — Hướng dẫn nhanh (lệnh `268CV`)

## 1. Cài đặt (làm một lần mỗi máy)
Chép 2 file vào cùng một thư mục: `268_convert_font.lsp`, `268cv.ini`
(ví dụ `C:\268CV\` hoặc thư mục dùng chung trên NAS `\\192.168.1.199\docker\...\268CV\`).

| Phần mềm | Cách nạp tự động |
|---|---|
| **AutoCAD** | Gõ `APPLOAD` → *Contents* (Startup Suite) → *Add* → chọn `268_convert_font.lsp`. Thêm thư mục chứa file vào *Options → Files → Support File Search Path* để tìm thấy `268cv.ini`. |
| **ZWCAD** | Gõ `APPLOAD` → *Startup* (Khởi động) → thêm file. Thêm thư mục vào *Options → Files → Support path*. |
| **OpenCAD Studio (Linux/Windows)** | Cần cài plugin "OpenCAD LISP & IDE". Mở IDE (`OCIDE`) → File → Open → chạy file; hoặc đặt dòng `(load "/đường/dẫn/268_convert_font.lsp")` vào script khởi động. |

Dùng: gõ **`268CV`** + Enter → hộp thoại hiện ra. Tích chọn chức năng, tích các tùy chọn bên dưới, bấm **Xử lý**.

## 2. Các tùy chọn trong hộp thoại
- **Gồm chữ trong block**: sửa trong định nghĩa block (không cần mở block). Mọi bản sao của block đó đổi theo.
- **Cho phép sửa xref riêng** (mặc định TẮT): bật mới được đụng tới xref, và chương trình vẫn hỏi lại một lần. Chỉ làm được trong **AutoCAD** (cần ObjectDBX). Sửa xref là sửa file xref gốc, các bản vẽ khác dùng chung cũng đổi.
- **Sao lưu file trước khi sửa** (mặc định TẮT): copy bản đã lưu trên đĩa thành `tên_fix01.dwg` (đã có thì `fix02`, `fix03`…). Xref cũng sao lưu cùng cách khi tích ô này.

## 3. Quy tắc cỡ chữ (nút 3 và 4)
Cỡ in (mm) = cao chữ ÷ mẫu số tỷ lệ (tỷ lệ lấy từ viewport trong layout; không có thì DIMSCALE; không có nữa thì hỏi).
**Từ v3.9:** mục 3 tự nhận tỷ lệ **theo từng vùng** của Model (bản vẽ có nhiều chi tiết 1:20, 1:75… không còn bị ép chung một tỷ lệ). Vùng không rõ tỷ lệ thì giữ nguyên cỡ chữ; dòng log "Tỷ lệ theo vùng" cho biết kết quả. Nhập tỷ lệ tay vào ô thì dùng đúng tỷ lệ đó cho cả bản vẽ. Font gốc SHX (vntimeh…) nay đổi sang Arial (giữ hệ số rộng của style, nên vẫn hẹp; không dùng Arial Narrow vì bản cũ thiếu chữ Việt dấu nặng); đổi riêng được trong `268cv.ini` mục `[FONT]`.
| Cỡ in | Xử lý |
|---|---|
| đúng 2,2 / 2,5 / 3,0 / 3,5 | giữ nguyên |
| nhỏ hơn 2,2 | tăng lên 2,2 |
| trên 2,2 và nhỏ hơn 3,0 | về 2,5 |
| 3,3 – 3,7 | về 3,5 |
| tiêu đề chính từ 6 trở lên | làm tròn số nguyên (11,6 → 12) |
| còn lại | nhận diện loại chữ (tiêu đề / tên phòng / kích thước / ghi chú) rồi căn về cỡ chuẩn; không nhận ra thì giữ nguyên |
Ngưỡng chỉnh được trong hộp thoại, hoặc mục `[CoChu]` của `268cv.ini`.

## 4. Font: tìm ở đâu, và cách thêm đường dẫn
Sau khi đổi font (nút 1), chương trình tự quét font theo thứ tự: LAN (NAS) → Internet → thư mục tự chọn. Font cài vào thư mục font của **người dùng** (không cần quyền quản trị) — mở lại CAD để nhận.

**Trong LAN:** tự dò `\\192.168.1.199\docker\kho-font-unicode\Unicode`.

**Ngoài LAN (cần mật khẩu):** tải qua `https://quangyen268.duckdns.org/font`. Nhập mật khẩu ở nút 5 → "Mật khẩu ngoài LAN…" (lưu trên máy). Mật khẩu KHÔNG nằm trong file LISP; máy chủ kiểm tra.
> Máy chủ font: `~/Claude/khofont-web` (Docker, chạy trên máy laodoc32). Tự quét lại kho font mỗi 5 phút; đổi mật khẩu bằng `./set-password.sh`.

**Thêm đường dẫn mới (cách 1, dễ nhất):** `268CV` → tích nút **6** → **Thêm đường dẫn…** → dán thư mục (ví dụ `D:\Fonts`) hoặc địa chỉ `https://...` → OK. Lưu riêng cho từng máy tại `%APPDATA%\268cv\268cv.ini` (Linux: `~/.config/268cv/268cv.ini`).

**Thêm đường dẫn mặc định cho cả công ty (cách 2):** sửa dòng `lan_uni=`, `lan_tcvn=`, `wan_url=`, `extra=` trong `268cv.ini` đặt cạnh file LISP. Có thể sửa luôn ở đầu file `.lsp` (mục `*cv-cfg*`).

## 5. Giới hạn đã biết
- Hộp thoại dùng DCL nên **không tô được màu nền nút** (xanh đậm khi chọn); chức năng chọn bằng ô tích.
- **Bảng (TABLE)** và **dimension trong vùng chọn** chưa sửa được tự động (báo trong dòng lệnh).
- Chỉ quét font TCVN3 (ABC) và VNI. Bảng mã VNI mới thử bằng ví dụ, chưa thử trên bản vẽ thật.
- Chưa thử trên AutoCAD/ZWCAD thật (mới thử bằng engine LISP của OpenCAD Studio với CAD giả lập).
- Sửa xref chỉ AutoCAD. ZWCAD/OpenCAD sẽ báo "không hỗ trợ".
- **OpenCAD Studio:** bấm Xử lý chỉ ghi nhận lựa chọn; bấm Enter (lặp lại lệnh) hoặc gõ `268GO` để chạy (bản vẽ lớn mất vài phút). Tỷ lệ/mật khẩu/đường dẫn nhập trong hộp thoại chính; mục 4 phải chọn đối tượng trước khi gõ 268CV; không đổi được font style (đổi bằng lệnh STYLE); không tự cập nhật.
