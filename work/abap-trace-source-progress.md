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
## CALL METHOD / CALL FUNCTION — r104
- Mốc 53382d7. Kiểm actual → formal theo tên, truyền tiếp field qua method và function, Data jump và Template cell. Nhiều nguồn hoặc có nhánh unresolved: hiển thị ứng viên, giữ formal tại chỗ. HTML offline kiểm bằng Chromium.
- Tái hiện r103 trên Chromium: payload-zip xuất hiện ở Data nhưng thiếu dòng nguồn; parser cắt lcl=>send thành lcl. Đã sửa đích gọi, ghép đối số theo tên và chiều section, và dùng chung một phép tính tập nguồn cho METHOD, FUNCTION, FORM. Parser đọc FUNCTION/ENDFUNCTION và các formal trong comment Local Interface khi có trong source.
- Regression: method gọi method rồi gọi function, FORM truyền component vào function rồi method, tham số viết đảo thứ tự, positional, hai nơi gọi, literal, mục tiêu ngoài source, DESTINATION và interface comment có divider. Với hai root s-a/s-b, Data liệt kê cả hai, bấm tên về formal dòng 10, Template giữ CODE.
- HTML r104: Chromium offline nhảy từ payload-zip/code/iv_code về dòng 2 và hiển thị Postal code tới call ngoài cùng; 0 HTTP(S), 0 lỗi JS. Đã smoke edit/save/clear, chuyển nguồn PERFORM, Excel clipboard, viewport 390/1440. Mô hình 80 chuỗi 4 lời gọi, thay đổi vị trí lấy field và thứ tự định nghĩa (seed 10429), đúng field/dòng nguồn ở tất cả các ca. Đây là kiểm tĩnh trên source, không chạy SAP/DDIC/RFC.
- Kiểm chứng revision phát hành (exit 0): parser 141, fast 283, full 293. Config, sample, syntax và inline freshness đạt.
## Chọn nơi gọi METHOD / FUNCTION — r105
- Mốc ccb3978. Data, Template và call tree dùng chung lựa chọn. Kiểm nguồn field, dòng nhảy, mô tả qua nhiều cấp, đổi ngược từ hai tab, literal và legacy.
- Parser đánh dấu nơi gọi phân giải được tới định nghĩa local, ghi section và index của từng đối số. Viewer dùng cùng registry với FORM để theo dõi lựa chọn và chỉ chiếu field theo nhánh đã chọn. Review độc lập phát hiện named argument có thể bị tính thêm là positional của formal bị bỏ qua; đã sửa và thêm regression.
- Chromium mở trực tiếp HTML r105 trong chế độ offline. Qua METHOD → FUNCTION → METHOD → FORM, 14 lượt chọn (seed 105) từ hai tab đều trả đúng alpha-zip dòng 2 hoặc beta-zip dòng 5 và đúng Postal A/B. Không có lỗi JavaScript hoặc request HTTP(S). Kiểm thêm chuỗi một nguồn, PERFORM selector/edit/save/clear, clipboard Excel và viewport 390/1440.
- Kiểm hữu hạn trên parser: 80 tổ hợp chuỗi method/function và vị trí lấy component (seed 10429). Kiểm phát hành: parser 145, fast 288, full 298, exit 0. Inline, configs, sample và syntax đạt. Phạm vi phân tích tĩnh từ source dán vào Viewer, không thực thi SAP.

## Sửa mô tả theo nơi gọi — r106
- Mốc d002f5e. Kiểm Save/Clear từ Data và Template, hai nguồn khác field, hai nơi gọi cùng field và tham số thiếu nguồn. Đối chiếu dòng nguồn, mô tả hiển thị và khóa lưu sau khi đổi qua lại.
- Tái hiện trên r105: trong chuỗi METHOD → FUNCTION → METHOD → FORM, ô ASSIGNMENT hiện đúng alpha-zip nhưng danh sách đích chỉnh sửa mất khóa theo nơi gọi khi tạo context của Template.
- Sửa context Template để giữ khóa khi sao chép khai báo. Với literal hoặc tham số bị bỏ qua, Data và Template dùng cùng khóa local theo nơi gọi. Khi sửa field có nguồn, ô nhập của Data hiển thị riêng mô tả field. Hai lời gọi cùng truyền một field có thể lưu hai mô tả khác nhau; xóa một mô tả trả về mô tả chung của field.
- Test DOM: Save/Clear hai chiều với hai field, cùng field tại hai call site, mô tả chung tự đặt, literal và omitted. Mô hình hữu hạn đối chiếu 24 chuyển trạng thái Save/Clear/Switch với runtime.
- HTML offline r106: Chromium kiểm cùng field và khác field qua METHOD → FUNCTION → METHOD → FORM, 8 lượt chọn seed 106, kiểm đọc lại ở tab kia và trở lại mô tả gốc. Kiểm lại 14 lượt nhảy khai báo seed 105, clipboard Excel và giao diện 390/1440 px. Không phát sinh lỗi JS hay HTTP(S). Fast 290, full 300, exit 0; inline, config, sample và syntax đạt.

## Lưu mô tả qua reload / export-import — r107
- Mốc fb5bcf3. Kiểm cùng field qua hai nơi gọi trong localStorage và trong config mở ở phiên trống. Trên mẫu mặc định, cùng METHOD PROCESS ở dòng 913 có scope HG4GUU khi mở Viewer và SR9B2M sau khi bấm Render.
- Startup và Render dùng cùng tên tài liệu. Với mẫu mặc định, chuẩn hóa khóa theo nơi gọi khi parse hoặc import, ưu tiên khóa hiện hành khi cả hai đã có mô tả. Mã vừa Render được giữ trong sessionStorage của tab để reload có thể dựng lại các nơi gọi. Config mô tả vẫn dùng với mã ABAP do người dùng mở ở phiên đích.
- Test tự động mở lại DOM với storage trước khi bootstrap, hoặc import JSON vào DOM mới, rồi đổi qua lại giữa một lời gọi từ METHOD và một CALL FUNCTION trực tiếp cùng truyền mail-zip. Data và Template hiển thị đúng hai mô tả. Kiểm import khóa cũ, export lại và xử lý xung đột. Mô hình hữu hạn 16 tổ hợp khóa cũ/mới xác nhận chuyển đổi lặp lại không đổi kết quả.
- Chromium mở HTML offline, sửa hai nguồn cùng trỏ alpha-zip dòng 2. Reload ngay trong tab, export qua nút, import file trong browser context sạch, reload sau import và đổi nguồn thêm 8 lượt (seed 107). Tất cả đúng field và mô tả; không có lỗi JavaScript hay request HTTP(S). Kiểm lại PERFORM, clipboard Excel và giao diện 390/1440 px.
- Release r107: npm run test:fast 292/292, npm test 302/302, exit 0. Inline/config/sample freshness, syntax và diff check đạt.

## Chained statements — r108
- Mốc 90676ef. Mở rộng phần chung trước dấu hai chấm, giữ thứ tự, vị trí, comment và từng nguồn trace. Kiểm parser/AST, Template Excel, chọn nguồn cùng dòng và lưu mô tả qua reload/export/import.
- Parser tách chuỗi trước khi phân loại lệnh. Mỗi mục có câu logic, vị trí nguồn và thứ tự riêng. Chuỗi khai báo struct dùng chung stack BEGIN/END OF. Tham số có dấu bằng trong lời gọi lồng nhau giữ nguyên biểu thức.
- Kiểm 102 cách ghép phần chung so với viết lệnh rời, cả trên một dòng và xuống dòng. Test bổ sung kiểm comment, literal, AST, chẩn đoán và block lồng nhau. Đây là tập ca hữu hạn.
- Chromium mở trực tiếp index.inline.html r108. Data và Template chọn đúng field qua METHOD → FUNCTION, phân biệt hai CALL FUNCTION cùng dòng cùng field sau sửa, reload và import vào phiên mới. Đã kiểm thêm 8 lượt đổi nguồn với seed 107, PERFORM/FORM, clipboard Excel và khung 390/1440 px.
- Release r108: parser 151/151, fast 299/299, full 309/309, exit 0. Syntax, diff và freshness của config, sample và inline đều đạt.

## Khai báo nhiều field trên cùng dòng — r109
- Đã push r108 (238a626) lên origin/main và xác minh SHA từ GitHub. Rà nguồn Data/Template qua PERFORM, CALL METHOD và CALL FUNCTION, gồm biến thường và field struct. Kiểm riêng identity của field, mô tả và vùng code được chọn khi nhảy.
- Tái hiện trên r108: Data nhận đúng tên biến nhưng click gv_alpha chọn cả chuỗi DATA. Parser cũng ghi BEGIN làm tên struct và thiếu field cho STATICS, CONSTANTS và CLASS-DATA. Đã sửa capture rule và danh mục struct, lưu tọa độ từng mục từ parser đến navigation.
- Xác minh trên r109 bằng Chromium offline: cùng dòng khai báo hai struct alpha và beta có cùng đoạn zip TYPE i. Qua PERFORM → CALL METHOD → CALL FUNCTION, sau 10 lần đổi nguồn (seed 109), click ID ở Data chọn đúng cột; Template WRITE hiển thị đúng mô tả đã sửa riêng. Kiểm nút Code cho từng khai báo và lời gọi, clipboard Excel và viewport 390/1440 px. Không có lỗi JavaScript hoặc request HTTP(S) trong ca trace.
- Đối chiếu 512 vị trí field với chuỗi nguồn ở 128 mẫu (seed 109), gồm CRLF, tab, dấu câu trong literal và tên field có chung tiền tố. Kiểm thêm biến dùng cùng một TYPES: dùng đúng tên instance, nhảy về field trong định nghĩa TYPES. Kiểm syntax, config/sample/inline freshness và review độc lập.
- Nếu có biến struct nhưng thiếu khai báo component, Data chọn đúng phần khai báo của biến cha cùng dòng. Bộ parser 153/153, fast 303/303, full 313/313, exit 0; đã kiểm lại Chromium offline và freshness trước khi đồng bộ main.

## Copy Template sang Excel — r110
- r109 dùng một td colspan trên dòng trống khi Copy Selected. Kiểm ba điểm vào Copy, Copy Selected và Copy All; đối chiếu cấu trúc ô trong HTML, TSV, cấp lồng và merge trong nội dung.
- Copy Selected và Copy All xuất chung một bảng; dòng trống gồm các ô đơn. Preview và bảng Excel thụt theo độ sâu nguồn; HTML/TSV dùng chung tọa độ cột. Chromium offline kiểm clipboard thật trên Copy riêng, Selected, All: A/B/C, đúng số dòng trống và merge nội dung giữ nguyên. Fast 303/303, full 313/313; inline/config/sample freshness đạt. Không có Excel desktop để kiểm paste trực tiếp.

## Copy toàn block theo cấp lệnh — r111
- Cả hai trạng thái Copy table only dùng chung bảng Excel, cấp thụt và dòng trống. Khi bỏ chọn, thêm các dòng tiêu đề và thông tin nguồn. Kiểm clipboard thật cho từng nút copy và kiểm cây lệnh từ parser đến Viewer.
- Chromium offline kiểm clipboard HTML và TSV cho 15 tổ hợp chọn ở cả hai chế độ (30 ca), Copy riêng và Copy All. Đối chiếu cột, dòng tiêu đề/nguồn, spacer và merge gốc. Fast 304, full 314, exit 0; inline/config/sample freshness đạt. Đã kiểm cây FORM/IF/DO/ELSE, CLASS/METHOD và FUNCTION. Chưa kiểm trên Excel desktop.

## Cột Excel cho các nhánh lồng nhau — r112
- r111 đặt thân WHEN ngang WHEN, thụt CATCH/CLEANUP so với TRY, ELSE của ON CHANGE OF so với ON CHANGE OF và để thân SELECT ngang SELECT. Sửa tại danh sách Template dùng chung cho preview và các chế độ copy. Ghép SELECT với ENDSELECT, dùng cùng điều kiện nhận diện vòng SQL với parser. Chuỗi literal và truy vấn con được loại khỏi xét câu lệnh ngoài.
- Test hồi quy kiểm cả HTML và TSV với tất cả block và với riêng các WRITE, gồm IF/ELSE bên trong ON CHANGE OF và hai SELECT lồng có SELECT SINGLE/INTO TABLE xen giữa. Parser kiểm literal và subquery chứa từ khóa SQL. Fixture sinh tự động đối chiếu 36 cặp và 32 bộ ba (seed 112), tổng 747 vị trí lệnh qua Viewer.
- Chromium mở trực tiếp bản inline offline. Hai chế độ × Copy riêng, Selected và All đúng cột A–D, đúng dòng trống ô đơn. 30 tổ hợp chọn của r111 cũng đạt. Smoke trace FORM, cập nhật Data/Template, clipboard editor và hai viewport 390/1440 px đạt. Máy không đăng ký Excel.Application để xác minh paste trong Excel desktop.
- Review độc lập phát hiện phần tử primitive trong JSON nhập có thể tạo block rỗng. Đã sửa và kiểm hồi quy. Parser 154/154, fast 306/306, full 316/316, exit 0. Kiểm freshness inline, config, sample và diff đạt.

## Migration rows sang operand có tên — r113
- Sáu lệnh xử lý chuỗi xuất một bản mỗi operand ở values; lưu nhãn ABAP trên keywordText. Viewer tạo operands có key theo vai trò. Template mặc định dùng wildcard cho các biến thể; Paths và trace dùng tên cụ thể. Cấu hình có rows[index] được đọc theo thứ tự cũ vì một index có thể chỉ các operand khác nhau theo biến thể.
- Test FIND và FIND PCRE dùng cùng đường dẫn source; SPLIT lặp target chọn đúng phần tử thứ hai. Nhập JSON cũ chuyển nhãn theo tên và số lần xuất hiện. Smoke Chromium offline mở artifact trực tiếp, copy cả hai chế độ ra HTML và TSV.
- Parser 154/154, fast 307/307, full 317/317. 10 lệnh xử lý chuỗi trong examples có keywordText và không còn danh sách rows trùng. Smoke FORM/Data/Template và giao diện 390/1440 px đạt; xác minh bản inline khớp source.

## Tách operand và chỉnh từng khai báo — r114
- Tái hiện trên r113: SELECT INTO mất đích thứ hai, WHEN OR và điều kiện chỉ cho sửa field đầu, WRITE string template thiếu liên kết. Kiểm parser, chọn field trong modal, Data ↔ Template, clipboard và artifact offline.
- Parser giữ riêng từng đích SELECT INTO, từng lựa chọn WHEN và các khai báo trong biểu thức, hai vế điều kiện và hai cận BETWEEN. Template cho chọn khai báo khi sửa. Đã kiểm sửa/xóa trong Data và Template, giữ field cùng tên ở hai struct và tham số FORM truy về caller. Giữ nguyên literal, nhãn tham số và WIDTH khi thay mô tả.
- r114: parser 159/159, fast 317/317, full 327/327. Seed 114 kiểm 48 biểu thức trên Viewer. Chromium mở HTML offline, kiểm sửa hai chiều và clipboard HTML/TSV cả hai chế độ; smoke FORM và giao diện 390/1440 px đạt. Đối chiếu bản inline, config và sample đạt. Chưa chạy Excel desktop hay prover.

## Biểu thức qua nhiều nơi gọi — r115
- Kiểm các field của đối số tại nơi gọi và các field của biểu thức trong thủ tục khi chọn nguồn A/B, sửa/xóa mô tả trên Data và Template.
- Tái hiện trên r114 hai tham số cùng trỏ một khai báo bị gộp trong hộp sửa, và tên khai báo ở nơi gọi trùng với tham số khác làm sai mô tả vế thứ hai. r115 giữ khóa sửa theo nguồn và tham số, thay tên theo từng operand trong biểu thức. PERFORM giữ nguyên đối số có offset/length và liên kết từng field tại nơi gọi; tham số nhận kết quả biểu thức giữ khai báo cục bộ.
- Regression: parser 162/162, fast 325/325, full 335/335. Chromium offline: hai nguồn qua FORM → METHOD → FUNCTION, sửa/xóa từ Data và Template, 20 bước seed 115. Kiểm hết 16 tổ hợp hai alias/override trên resolver. Smoke FORM, clipboard, 390/1440 px và kiểm freshness HTML đạt. Kiểm trên Viewer, chưa chạy chương trình trong SAP.

## Mô tả chung theo khai báo gốc — r116
- Quy tắc do người dùng xác nhận thay thế cách lưu riêng ở r115 cho các field đã truy được gốc. Kiểm đổi nguồn, sửa/xóa từ Data và Template, cấu hình cũ và field struct.
- Bài học đã kiểm chứng ngày 2026-12-03, thay thế quy tắc lưu riêng ở r115. Nguồn được chọn dùng để truy về khai báo. Mô tả thuộc về khai báo và đường dẫn thành phần đầy đủ. Khi hai tham số cùng nhận aa, sửa từ bất kỳ tham số nào phải cập nhật aa, cả hai tham số và mọi tham chiếu đến aa trên Data/Template. Clear trả về mô tả trong code hoặc tên kỹ thuật. Với một kết quả tính toán hay literal, giữ mô tả riêng của tham số khi chưa truy được một field gốc.
- Khi kiểm lại: chạy node tests/run.js contracts --focus=data-catalog và node tests/run.js contracts --focus=config-export. Trên Chromium, r115 tái hiện lỗi dòng aa giữ nhãn cũ khi sửa ở FUNCTION. r116 đạt 20 lượt chọn nguồn/sửa/xóa qua FORM → METHOD → FUNCTION (seed 116), 16 tổ hợp alias và mô tả, cùng thử xuất cấu hình thật từ r115 rồi nhập r116. Nếu các mô tả cũ của cùng gốc mâu thuẫn, giữ bản cũ để xuất lại dưới LEGACY_PERFORM_CHAIN và tránh tự áp dụng khi Clear.
- Bản phát hành r116 đạt 327/327 test fast và 337/337 test full.

## Kiểm truyền nguyên struct qua ba tầng gọi
- Trên bản HTML offline r116, truyền nguyên struct qua PERFORM → CALL METHOD → CALL FUNCTION, rồi dùng hai field trong IF. Từ Data và Template, đổi nguồn, sửa và xóa mô tả. Sau mỗi thao tác, đối chiếu field nguồn, field bên cạnh và nguồn còn lại. Kiểm thêm hai đường dẫn ship-zip và bill-zip cùng kiểu và cùng chú thích, tham số CHANGING, struct có mô tả riêng và hai biến cùng tên ở hai FORM.
- Chromium chạy 18 bước cho mỗi fixture (seed 117). Test resolver duyệt 32 trạng thái gồm hai nguồn và 16 tổ hợp mô tả của bốn field. Cả hai cách kiểm đều giữ đúng field gốc theo scope và đường dẫn thành phần.
- Build độc lập bằng scripts/build-inline-viewer.py cho HTML trùng từng byte với viewer/index.inline.html (r116). Đã mở chính bản build này trong Chromium offline và chạy lại chuỗi sửa/xóa với hai đường dẫn lồng nhau.
- Kết quả cuối: npm run test:fast đạt 329/329 và npm test đạt 339/339.

## Xem khai báo khi rê chuột — r117
- Mục tiêu: rê lên biến trong ABAP hoặc Technical ID ở Data để xem đoạn code khai báo gốc theo nguồn đang chọn. Popup dùng cùng mô hình trace với Data và phạm vi cột của parser. Không hiển thị source đã cũ sau khi sửa input hoặc dán JSON.
- Ca kiểm: WRITE pd_zip trong FORM nhận lần lượt ls_order-zip và ls_customer-zip; đổi nguồn, kiểm dòng/cột, Escape, sửa input trước Render và dựng lại HTML offline.
- Chromium offline ở 1600 px và 390 px, seed 117: đổi nơi gọi 10 lượt trên mỗi kích thước. Rê vào pd_zip hoặc focus Technical ID đều trỏ về đúng tên và đúng đoạn zip TYPE string, kể cả khi city nằm cùng dòng. Escape và sửa input trước Render đều ẩn popup. Đã kiểm font JetBrains Mono tải từ HTML, popup nằm trong viewport, không phát sinh request HTTP(S).
- Kiểm hồi quy: fast 329/329, full 341/341; runtime và build-inline --check đạt trên r117. IF ls_order-zip = zip phân biệt field và biến độc lập ở vế phải.

## Gạch dưới các biến có popup — r118
- Tái hiện trên HTML r117 bằng Chromium offline với mẫu mặc định: không biến nào trong 10 mục của FREE ở dòng 1856–1866 mở popup. Parser đã gắn đủ 10 khai báo vào values.raw.decl; Viewer tìm theo dòng đầu FREE thay vì phạm vi của từng mục.
- Kiểm chính: rê thật trên từng tên sau khi cuộn tới cuối mẫu; đổi nguồn của tham số FORM; đối chiếu gạch dưới và popup ở code và Data, trước/sau sửa input, với bàn phím và ở kích thước 390 px.
- Chromium offline r118: cả 10 tên trong FREE có nét đứt và mở đúng dòng khai báo. Hai viewport 390/1500 px giữ đúng năm dòng ABAP, mỗi dòng cao 19.5 px; cuộn ngang bằng chuột di chuyển code và giữ nguyên cột số dòng. Di chuột từ tên vào popup qua nhiều bước vẫn đọc và cuộn được.
- Hai lượt chạy ở 390/1600 px, mỗi lượt 10 lần chọn nguồn có seed: code và Data cùng mở đúng field zip của struct đã chọn, Escape và thay đổi input đóng popup, không có request HTTP(S). Fast 329/329, full 342/342; đã chạy lại navigation sau thay đổi cuối và kiểm độ mới HTML.

## Cảnh báo trùng mô tả trên nhánh gọi — r119
- Quy tắc đã chốt: lấy scope nơi mở editor, các caller đã chọn và các lời gọi con trên nhánh đó. Khi sửa bên trong B của A → B → C, bỏ A → X, caller chưa chọn và các alias về cùng field gốc.
- Kiểm từ cả Data và Template: cảnh báo trước khi lưu; quay lại giữ bản nháp, xác nhận mới lưu. Kiểm cả xóa mô tả, field struct và chuyển nguồn.
- Bài học đã kiểm chứng ngày 2026-12-04: dùng scope của dòng Data hoặc block Template để xác định nhánh, dùng khóa override của khai báo gốc để nhận diện biến. Hai thông tin này khác nhau khi tham số trỏ về field của caller. Tên hiển thị được so sau chuẩn hóa, bỏ khoảng trắng hai đầu, không phân biệt hoa/thường và giữ dấu.
- Chạy lại bằng `node tests/run.js viewer --focus description-collision`: 4/4 ca, gồm 16 lần đổi caller với seed 119, FORM → METHOD → FUNCTION và sửa từ field global. Chromium chạy HTML offline đã mở popup ở cả Data và Template, chỉ liệt kê lv_b thuộc FORM:CALLER_ACTIVE dòng 5; quay lại giữ nháp, xác nhận lưu đúng lv_a. Không có request HTTP(S) hay lỗi trang. Fast 333/333, full 346/346; HTML inline --check đạt.
