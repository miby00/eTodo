-module(eTaskDetailsLayout_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("wx/include/wx.hrl").

right_details_fit_test_() ->
    case os:getenv("ETODO_GUI_TESTS") of
        "1" -> {timeout, 30, fun right_details_fit/0};
        _ -> []
    end.

right_details_fit() ->
    {module, eGuiFunctions} = code:ensure_loaded(eGuiFunctions),
    {ok, Cwd} = file:get_cwd(),
    ok = file:set_cwd(code:priv_dir(eTodo)),
    WX = wx:new(),
    try
        wxSystemOptions:setOption("mac.listctrl.always_use_generic", 1),
        Xrc = wxXmlResource:get(),
        wxXmlResource:initAllHandlers(Xrc),
        true = wxXmlResource:load(Xrc, "eTodo.xrc"),
        Frame = wxFrame:new(),
        true = wxXmlResource:loadFrame(Xrc, Frame, WX, "mainFrame"),
        try
            Bar = wxFrame:getMenuBar(Frame),
            [?assertEqual(wxXmlResource:getXRCID(Name), wxMenuBar:findMenuItem(Bar, "File", Label))
             || {Name, Label} <- [{"protectedListsMenuItem", "Protected lists..."},
                                   {"taskSecretMenuItem", "Task secret/password..."}]],
            [true = wxXmlResource:attachUnknownControl(Xrc, Name, wxPanel:new(Frame))
             || Name <- ["descAreaPreview", "commentAreaPreview", "msgTextWin",
                         "workLogReport", "timeLogReport", "scheduleReport"]],
            [true = wxXmlResource:attachUnknownControl(
                      Xrc, Name, wxStyledTextCtrl:new(Frame))
             || Name <- ["descriptionAreaSTC", "commentAreaSTC"]],
            Parent = wxXmlResource:xrcctrl(Frame, "taskSplitPanel", wxPanel),
            Edit = wxXmlResource:xrcctrl(Frame, "taskEditPanel", wxPanel),
            Text = wxXmlResource:xrcctrl(Frame, "taskTextPanel", wxPanel),
            List = wxXmlResource:xrcctrl(Frame, "mainTaskList", wxListCtrl),
            put({wxObj, "taskSplitPanel"}, Parent),
            put({wxObj, "taskEditPanel"}, Edit),
            put({wxObj, "taskTextPanel"}, Text),
            put({wxObj, "mainTaskList"}, List),
            [begin
                 wxListCtrl:insertColumn(List, N, "Column"),
                 wxListCtrl:setColumnWidth(List, N, 300)
             end || N <- lists:seq(0, 7)],
            wxWindow:setSize(Parent, {850, 650}),
            wxWindow:layout(Parent),
            wxSizer:calcMin(wxWindow:getSizer(Parent)),
            eGuiFunctions:setTaskDetailsPosition(true, Frame),
            eGuiFunctions:showTaskDetails(true, Frame),
            [assert_layout_fits(Parent, Edit, Width)
             || Width <- [700, 850, 1024, 1440]],
            eGuiFunctions:showTaskDetails(false, Frame),
            wxWindow:setSize(Parent, {850, 650}),
            wxWindow:layout(Parent),
            ?assertNot(wxWindow:isShown(Edit)),
            ListPanel = wxSizerItem:getWindow(
                          wxSizer:getItem(wxWindow:getSizer(Parent), 0)),
            ?assertMatch({850, _}, wxWindow:getSize(ListPanel)),
            eGuiFunctions:setTaskDetailsPosition(false, Frame),
            eGuiFunctions:showTaskDetails(true, Frame),
            {0, BottomY} = wxWindow:getPosition(Edit),
            ?assert(BottomY > 0),
            eGuiFunctions:setTaskDetailsPosition(true, Frame),
            assert_layout_fits(Parent, Edit, 850)
        after
            wxWindow:destroy(Frame),
            timer:sleep(500)
        end
    after
        wx:destroy(),
        file:set_cwd(Cwd)
    end.

assert_layout_fits(Parent, Edit, Width) ->
    wxWindow:setSize(Parent, {Width, 650}),
    wxWindow:layout(Parent),
    {X, _} = wxWindow:getPosition(Edit),
    {EditWidth, _} = wxWindow:getSize(Edit),
    ?assert(X >= 100),
    ?assert(EditWidth >= 200),
    ?assert(X + EditWidth =< Width).
