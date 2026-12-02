# Trace khai báo r102 — mốc 192ec58. Kiểm scope, TYPE lồng, nguồn synthetic và toán hạng biểu thức từ parser đến Data/Template.

- Phạm vi: liên kết DATA thường và component tĩnh trong source đang parse. Tài liệu SAP: https://help.sap.com/docs/abap-cloud/abap-keywords-standard-abap/ABENSTRUCTURE_COMPONENT_SELECTOR.html
- Parser: tra tên theo procedure, tham số method, class, global; root ở scope gần nhất chặn field cùng tên ở scope ngoài. Mở rộng component dùng named TYPE và chặn vòng lặp. Assignment lưu thêm các toán hạng resolve được.
- Viewer: Data nhảy về field khai báo, hoặc về struct cha nếu chỉ biết cha. Khi thiếu cả cha, vẫn sửa được mô tả và không có đích nhảy. Template giữ toán tử giữa các mô tả.
- Regression: đã tái hiện lỗi scope và sửa lỗi hồi quy nhận FIELD-SYMBOL(ls_item) thành component. npm run test:fast (267), npm test (277), syntax, config, sample và inline freshness đều đạt.
- Kiểm scope: so với mô hình hữu hạn 16 tổ hợp global/local, thêm 150 ca với seed 120202. Đã kiểm riêng method có class attribute trùng tên global.
- Chromium offline: trong fixture, bấm addr-inner-zip đưa tới zip TYPE i ở dòng 3; scope FORM:F ở dòng 14. Đã kiểm dark và copy/paste bảng Excel ở 390/1440px, luồng chỉnh mô tả và chuyển nguồn PERFORM. Không có HTTP(S) trong smoke. Build v2026.12.02-r102.
- Giới hạn: chưa chạy trên hệ thống SAP hoặc tra dictionary bên ngoài. Các regression có thể chạy lại bằng npm test.
## PERFORM/FORM — r103
- Mốc ban đầu 5752378. Kiểm chuỗi truyền field, truyền struct rồi lấy field trong FORM, và đổi nơi gọi. Đối chiếu tên, comment, dòng nguồn trong Data/Template.
- Đã tái hiện trên Chromium: trước sửa, Data ghi m-zip ← p ← alpha và nhảy tới FORM dòng 12. Sau sửa, leaf q ← m-zip ← p-zip ← alpha-zip nhảy tới khai báo field dòng 2; đổi source beta thì nhảy dòng 5 và Template đổi comment tương ứng.
- Parser chỉ thêm nguồn field thật của struct trong scope gốc. Giải đến khi tập declaration ổn định, gồm chuỗi khai báo ngược 55 FORM có vòng gọi. External IN PROGRAM, field thiếu và actual literal đã có regression.
- Data và Template dùng chung phép nối đường dẫn component; đã kiểm cả q-zip ← p-zip ← addr-inner-zip qua USING và CHANGING. Hai formal trong một phép cộng lấy đủ comment của hai field.
- Đã chạy npm run test:parser (134), npm run test:fast (273), npm test (283), và sau đó nhóm data-catalog mở rộng (6/6). Mô hình hữu hạn 54 tổ hợp độ sâu/section/vị trí lấy field. Chromium file offline chọn 2 source trên 8 lượt, seed 529, xác nhận dòng input sau khi click và mô tả tương ứng; không có lỗi JS hay HTTP(S). Đã smoke giao diện tối trên màn hình 390/1440px, Excel clipboard, edit/save/clear và đồng bộ selector. Build r103, inline --check đạt.
