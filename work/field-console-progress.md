# Mockup Field Console cho ABAP Viewer

Phạm vi: mockup offline ở `mockups/field-console/index.html`, dùng parser và config thực của repo. Nguồn giao diện là thư viện Field Console UI local. CSS, font và giấy phép đã đối chiếu hash với thư viện.
Kiểm thử dự kiến: desktop và 390 px, Render khi thay input, tab Template/Data bằng chuột và bàn phím, font thực, giới hạn cuộn bảng và request mạng.

Đã mở file HTML trong Chromium offline ở 1440 và 390 px. Hai font tải từ file local, số lỗi JS/console và request HTTP bằng 0. Input mẫu 14 dòng cho 12 statement, 4 khai báo. Đã kiểm chuyển tab bằng phím mũi tên, sửa và Render, nhảy về dòng 2 và reset. Bảng mobile rộng 470 px cuộn trong vùng 364 px, trang giữ rộng 390 px. Suite fast 232/232.
