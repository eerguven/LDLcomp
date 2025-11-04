$(document).ready(function(){
    $.get("http://ipinfo.io", function(response) {
      Shiny.onInputChange("getIP", response);
    }, "json");
  });

$(document).on('shiny:inputchanged', function (event) {
   
    if(event.name == "go"){
        console.log(event.name);
        console.log($("#ResultData").html())  

        
     }
    //ROCplot

});

$(document).ready(function(){
    $.get("http://ipinfo.io", function(response) {
      Shiny.onInputChange("getIP", response);
    }, "json");
  });
$(document).on('shiny:connected', function (event) {
    $(".aboutSidebarPanel").attr("class","aboutSidebarPanel")


    var tcParent = document.getElementById("numericTC").parentNode
    var elementTcROw = document.createElement("div");
    elementTcROw.className = "row col-12 justify-content-end input-icons icon"
        var elementTc = document.createElement("i");
        //elementTc.innerText = "mg/dL";
        elementTcROw.appendChild(elementTc)
        tcParent.insertBefore(elementTcROw, tcParent.childNodes[2]);

        var tgParent = document.getElementById("numericTG").parentNode
        var elementTgROw = document.createElement("div");
        elementTgROw.className = "row col-12 justify-content-end input-icons icon"
        var elementTg = document.createElement("i");
        //elementTg.innerText = "mg/dL";
        elementTgROw.appendChild(elementTg)
        tgParent.insertBefore(elementTgROw, tgParent.childNodes[2]);

        var hdlParent = document.getElementById("numericHDL").parentNode
        var elementHdlROw = document.createElement("div");
        elementHdlROw.className = "row col-12 justify-content-end input-icons icon"
        var elementHDL = document.createElement("i");
        //elementHDL.innerText = "mg/dL";
        elementHdlROw.appendChild(elementHDL)
        hdlParent.insertBefore(elementHdlROw, hdlParent.childNodes[2]);

        $("#ResultData").on('DOMSubtreeModified',function(){
            var elements = document.querySelectorAll("a[data-mdlJson]");
            if(elements.length>0){
                setModals()
            }
        })
       
});

function setModals(){
    var elements = document.querySelectorAll("a[data-mdlJson]");
    $.each(elements,function(key,item){
        if(item.onclick == null){
            var btnItem = document.getElementById(item.id);
            item.onclick = function test(){
                test2(btnItem)
            };
        }
    })
}
function test2(item){
    var jsonData = JSON.parse(item.dataset.mdljson);
    //alert(jsonData[0].body);
    // imageUrl: 'https://unsplash.it/400/200'
    // swal({
    //     title:  jsonData[0].title,
    //     text: 'Modal with a custom image.',
    //     imageUrl: "https://unsplash.it/400/200",
    //     imageWidth: 400,
    //     imageHeight: 200,
    //     imageAlt: 'Custom image',
    //     animation: false
    //   })
    console.log(jsonData)
    if(jsonData[0].image){
        Swal.fire({
            imageUrl:"/images/"+ jsonData[0].body,
            imageAlt: 'A tall image',
             imageWidth: "auto",
            imageHeight: 200,
          })
    }else{
        Swal.fire({
            title:jsonData[0].title,
            text:jsonData[0].body,
          })
    }
    
//     swal({
//         jsonData[0].title,
//         "<img src ='"+ jsonData[0].body+"' />"
// });

}
function printElement(id,title){
    var divContents = document.getElementById(id).innerHTML;
    var a = window.open('', '');
    a.document.write('<html>');
    a.document.write('<body style="display: tabble-cell; vertical-align:middle">');
    a.document.write('<body > <h1>'+title+' <br>');
    a.document.write('<div style="margin-left:100px">')
    a.document.write(divContents);
    a.document.write('</div></body></html>');
    a.document.close();
    a.print();
}