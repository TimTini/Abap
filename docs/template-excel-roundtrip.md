# Chỉnh Template Editor bằng Excel

## Mục đích

Tính năng Excel round-trip cho phép copy một Template Key từ Viewer sang Excel, sửa nội dung hoặc định dạng, sau đó paste trở lại Template Editor.

Placeholder được giữ ở dạng thô, ví dụ `{values.target.finalDesc}`. Viewer chỉ lưu thay đổi khi người dùng bấm **Apply**.

## Khi dùng

Dùng tính năng này để đổi màu, font, căn lề hoặc điều chỉnh nhiều ô cùng lúc trong Excel. Bạn cũng có thể sửa JSON của key trực tiếp trong Template Editor và xem kết quả ở Live preview.

Tính năng hiện không đọc hoặc ghi file `.xlsx`. Dữ liệu được trao đổi qua clipboard HTML của Excel.

## Điều kiện trước khi làm

- Mở `viewer/index.html` hoặc `viewer/index.inline.html` bằng Chrome.
- Viewer phải hiển thị phiên bản `v2026.07.26-r80` trở lên.
- Máy có Excel hoặc ứng dụng bảng tính cung cấp clipboard `text/html`.
- Đã parse ABAP và mở tab **Template**.

Nếu Viewer đã mở từ trước khi cập nhật, nhấn `Ctrl+F5` để nạp lại JavaScript và CSS.

## Bước làm

1. Bấm **Template Editor** trên thanh công cụ.
2. Chọn Template Key cần sửa, ví dụ `READ_TABLE`.
3. Bấm **Copy to Excel**.
4. Paste vào một vùng trống trong Excel.
5. Sửa text, placeholder hoặc định dạng được hỗ trợ.
6. Chọn đúng toàn bộ vùng vừa paste và nhấn `Ctrl+C`.
7. Quay lại Viewer, bấm **Paste from Excel**.
8. Chọn chế độ dán rồi nhấn `Ctrl+V` trong vùng **Click here, then press Ctrl+V**. Có thể đổi chế độ sau khi dán.
9. So sánh **Before** và **After**. Viền đứt đánh dấu ô thay đổi. Kiểm tra số vùng, placeholder, ô gộp và khung viền trước khi thay.
10. Bấm **Replace selected key** để thay ranges trong bản nháp của modal.
11. Bấm **Apply** để lưu các template đã sửa.

**Back** và `Esc` hỏi trước khi bỏ thay đổi chưa lưu. **Apply** lưu tất cả key đã sửa. Nội dung chỉ đang xem ở **After** chưa thuộc bản nháp.

### Chọn chế độ dán

| Chế độ | Thay đổi trong key đã chọn |
|---|---|
| Paste All | Thay cả nội dung lẫn định dạng bằng vùng đã sao chép. |
| Paste Format Only | Giữ chữ và placeholder theo tọa độ. Thay định dạng, viền và vùng gộp. Cần clipboard HTML. |
| Paste Text Only | Giữ định dạng và vùng gộp. Thay toàn bộ nội dung bằng chữ và placeholder vừa dán. |

Hai chế độ dán một phần vẫn áp dụng cho cả key. Hãy sao chép đủ vùng từ A1. Nếu vùng gộp che nội dung cần giữ, Viewer báo tọa độ và chặn thay thế. Sửa vùng gộp hoặc chọn chế độ phù hợp rồi kiểm tra lại.

**Removed** báo placeholder bị mất. **Invalid path** báo lỗi cú pháp. **Possible typo** gợi ý một path gần giống, chỉ sửa khi bấm **Use**. **Not found in sample** nghĩa là chưa thấy path trong tối đa 16 object khớp key. Hãy thử ABAP có biến thể cần dùng. Viewer không tự sửa path.

### Chỉnh bản nháp

- Dán từ Excel tự dọn JSON. Với mẫu cũ, dùng **Optimize JSON**. Viewer bỏ chuỗi rỗng dư thừa, giữ khoảng trắng, định dạng, ô gộp và giá trị rỗng dùng để xóa chữ của lớp dưới. Một ô `{}` ở góc cuối có thể cần để giữ kích thước bảng.
- Chọn ô để đến JSON hoặc đặt con trỏ trong JSON để đánh dấu vùng trên Live preview. Nhấp đúp ô hoặc nhấn `F2`, sửa chữ hoặc chèn placeholder rồi chọn **Save cell**. Nếu tiêu đề là một vùng, thay đổi áp dụng cho cả vùng.
- **Undo** (`Ctrl+Z`) và **Redo** (`Ctrl+Y`) hoạt động trên các key trong lần mở Editor hiện tại, tối đa 60 bước. Sau khi sửa JSON, hãy dán lại nếu cần so sánh với bản nháp mới.

## Format được hỗ trợ

Viewer nhập các thuộc tính sau:

- Text và placeholder.
- Màu nền và màu chữ.
- Font và cỡ chữ.
- Bold, italic và underline.
- Align, valign và wrap.
- Merge thật từ `rowspan` hoặc `colspan`.
- Border ngoài khép kín, lưu bằng token `outside-thin`.

Khi copy sang Excel, border `outside-thin` được xuất thành đường `0.5pt`.

Các thuộc tính trình bày phụ do Excel tự sinh như `width`, `height`, `padding-*`, `background-*` và `text-wrap-mode` không được lưu vào template.

## Kiểm tra

Sau khi paste vào `.template-excel-paste-zone`, kiểm tra panel **Paste Excel into `<Template Key>`**:

1. Kiểm tra dòng trạng thái phải ghi `Excel preview created successfully.` hoặc thông báo có cảnh báo.
2. Kiểm tra số hàng và cột trong preview đúng với vùng đã copy.
3. Kiểm tra placeholder vẫn còn dấu `{}` và chưa bị resolve.
4. Kiểm tra từng outline, đặc biệt các border range nằm liền nhau.
5. Bấm **Replace selected key**, sau đó kiểm tra Template JSON và Live preview.
6. Bấm **Apply**, đóng rồi mở lại Template Editor để xác nhận cấu hình đã được lưu.

Với template mẫu `READ_TABLE`, kiểm tra tự động hiện dùng bảng 4 hàng × 80 cột và xác nhận đủ 12 border range sau vòng Copy → Excel → Copy → Paste.

Chạy các lệnh sau từ thư mục gốc của repo.

```powershell
node tests/run.js viewer --focus template-excel-roundtrip
npm run test:fast
uv run python scripts/build-inline-viewer.py --check
```

## Lỗi thường gặp

### Chỉ còn border đầu tiên

Excel có thể lưu cạnh trái của range sau dưới dạng cạnh phải của ô đứng trước. Viewer `v2026.07.26-r80` trở lên sẽ mirror cạnh dùng chung trước khi dựng lại từng outline.

Nếu vẫn dùng Viewer cũ, nhấn `Ctrl+F5`, copy template sang một vùng Excel mới rồi thực hiện lại. Không dùng vùng Excel đã nhận border sai từ phiên bản cũ.

### Ô chứa placeholder có border riêng

Text và placeholder được lưu bằng range overlay, ví dụ `A1`, trong khi format có thể nằm ở `A1:T1`. Viewer mới không cho overlay text thu hẹp phạm vi border.

Nếu Excel đã nhận border riêng quanh `A1` từ phiên bản cũ, phải copy lại template sau khi reload Viewer.

### Chỉ nhận text, mất format

Clipboard không có `text/html` nên Viewer dùng TSV fallback. Panel sẽ báo rằng format, merge và border đã mất.

Thực hiện `Ctrl+C` trực tiếp trên vùng Excel. Không copy text từ formula bar hoặc từ ứng dụng trung gian.

### Có cảnh báo cạnh border rời

Schema template chỉ hỗ trợ outline khép kín. Các cạnh đơn lẻ không tạo thành hình chữ nhật sẽ bị bỏ qua và được ghi trong danh sách cảnh báo.

Trong Excel, chọn chính range đang import, ví dụ `A1:T1`, nhấn `Ctrl+1`, chọn **Border → Outline → OK**, rồi nhấn `Ctrl+C` lại.

### Paste vượt giới hạn

Hàm `parseClipboardPayload` từ chối bảng vượt một trong các giới hạn:

- 500 hàng.
- 200 cột.
- 20.000 ô.
- 2 MB clipboard HTML.
- 250 KB CSS hoặc 5.000 CSS rule.

Giảm vùng Excel xuống tối đa 500 hàng × 200 cột và không quá 20.000 ô trước khi nhấn `Ctrl+C`.

## Link nguồn

- [Mã nguồn Excel round-trip](../viewer/app/template/00-excel-roundtrip.js) — codec clipboard HTML/TSV, border reconstruction và giới hạn import.
- [Template Editor](../viewer/app/template/02-form-editor.js) — panel paste, preview, Replace và Apply.
- [Regression test](../tests/viewer-contracts.template.test.js) — các trường hợp placeholder, CSS Excel, merge và shared border edges.
- [GitHub repository](https://github.com/TimTini/Abap) — lịch sử commit và mã nguồn đã đồng bộ.
