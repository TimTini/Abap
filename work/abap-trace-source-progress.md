# Trace khai báo r102 — mốc 192ec58. Kiểm scope, TYPE lồng, nguồn synthetic và toán hạng biểu thức từ parser đến Data/Template.

- Phạm vi: liên kết DATA thường và component tĩnh trong source đang parse. Tài liệu SAP: https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/ABENSTRUCTURE_COMPONENT_SELECTOR.html
- Parser: tra tên theo procedure, tham số method, class, global; root ở scope gần nhất chặn field cùng tên ở scope ngoài. Mở rộng component dùng named TYPE và chặn vòng lặp. Assignment lưu thêm các toán hạng resolve được.
- Viewer: Data nhảy về field khai báo, hoặc về struct cha nếu chỉ biết cha. Khi thiếu cả cha, vẫn sửa được mô tả và không có đích nhảy. Template giữ toán tử giữa các mô tả.
- Regression: đã tái hiện lỗi scope và sửa lỗi hồi quy nhận FIELD-SYMBOL(ls_item) thành component. npm run test:fast (267), npm test (277), syntax, config, sample và inline freshness đều đạt.
- Kiểm scope: so với mô hình hữu hạn 16 tổ hợp global/local, thêm 150 ca với seed 120202. Đã kiểm riêng method có class attribute trùng tên global.
- Chromium offline: trong fixture, bấm addr-inner-zip đưa tới zip TYPE i ở dòng 3; scope FORM:F ở dòng 14. Đã kiểm dark và copy/paste bảng Excel ở 390/1440px, luồng chỉnh mô tả và chuyển nguồn PERFORM. Không có HTTP(S) trong smoke. Build v2026.12.02-r102.
- Giới hạn: chưa chạy trên hệ thống SAP hoặc tra dictionary bên ngoài. Các regression có thể chạy lại bằng npm test.
