# Mockup Field Console cho ABAP Viewer

Phạm vi: mockup offline ở `mockups/field-console/index.html`, dùng parser và config thực của repo. Nguồn giao diện là thư viện Field Console UI local. CSS, font và giấy phép đã đối chiếu hash với thư viện.
Kiểm thử dự kiến: desktop và 390 px, Render khi thay input, tab Template/Data bằng chuột và bàn phím, font thực, giới hạn cuộn bảng và request mạng.

Đã mở file HTML trong Chromium offline ở 1440 và 390 px. Hai font tải từ file local, số lỗi JS/console và request HTTP bằng 0. Input mẫu 14 dòng cho 12 statement, 4 khai báo. Đã kiểm chuyển tab bằng phím mũi tên, sửa và Render, nhảy về dòng 2 và reset. Bảng mobile rộng 470 px cuộn trong vùng 364 px, trang giữ rộng 390 px. Suite fast 232/232.

Chỉnh theo yêu cầu giữ bảng Excel: mockup dùng trực tiếp script và template renderer của Viewer r98. Đã bỏ renderer dạng thẻ riêng. Chrome offline 1440 và 390 px đều hiển thị bảng thật và Copy All tạo clipboard có bảng HTML cùng text/plain. Template Form mở được ở cả hai kích thước. Chưa thử dán vào Excel desktop.

## Áp dụng lên Viewer chính
Dùng chung assets và skin từ viewer cho cả hai trang. Giữ các service, input mẫu, Template và Data của Viewer chính. Kiểm thêm theme cũ, font nhúng, clipboard và bản inline độc lập.

Viewer chính r99 dùng Field Console dark-only. Config cũ có theme light vẫn nhập được. Builder nhúng 6 font WOFF2 và cả hai giấy phép OFL vào file HTML độc lập. Harness kiểm freshness bằng builder thật. Review độc lập đã kiểm lại artifact sau khi build.
Đã chạy npm run test:fast (232 đạt), npm test (242 đạt), kiểm freshness HTML/config/sample. Chromium offline 1440 và 390 px mở được cả hai entry, tải được hai họ font, giữ bảng Excel, copy HTML và text, paste vào preview. Bản standalone chỉ đọc chính file HTML. Đã kiểm round trip config JSON, lưu/xóa mô tả Data và đồng bộ 3 selector FORM. Chưa thử clipboard với Excel desktop.
