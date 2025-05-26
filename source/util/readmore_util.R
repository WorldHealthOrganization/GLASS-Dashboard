#
# Code developed by Epi-interactive (www.epi-interactive.com)
# CLIENT: WHO
# PROJECT: GLASS Dashboard
# DATE: 14/11/2024
#
# Code users agree to appropriately acknowledge the code developer using the following citation: Code developed by Epi-interactive (www.epi-interactive.com) for WHO for GLASS Dashboard, 25/01/2023.
# Restrictions regarding sharing and distributing the code of this project may apply, please contact Epi-interactive for clarification or consult our Services Agreement (if provided as part of the contract).
# Restrictions may include:
#  - the distribution of any source codes, header files, make files, or libraries of the software.
#  - any merging, compiling, or copying of the software.
#  - alteration or removal of any notices in or on the software or within the documentation included within the software.
#  - any distribution of the software that is not conducted with approval from Epi-interactive.
#  - disclosure of any source codes pertaining to the software to third parties not included in this agreement.
#
#

readmoreJSGeneration <- function(init_text, more_text, class_name) {
    # note: init_text, more_text cannot include new lines characters

    link_class <- paste0(class_name, "showlink")

    discriptionJS <- paste0('
        $(document).ready(function() {
            // Configure/customize these variables.
            var descriptionMoretext = "Show more >";
            var descriptionLesstext = "Show less";

            $(".', class_name, '").each(function() {
                var c = "<p>', init_text, '</p>";

                var h = "', more_text, '<br><br>";
                var html = c + "<span class=\\\"showMoreDescriptioncontent readMoreSpan\\\"><span>" + h
                  + "</span><a href=\\\"\\\" class=\\\"', link_class, '\\\">"
                  + descriptionMoretext + "</a></span>";
                $(this).html(html);
            });

            $(".', link_class, '").click(function(){
                if($(this).hasClass("descriptionShowLess")) {
                    $(this).removeClass("descriptionShowLess");
                    $(this).html(descriptionMoretext);
                } else {
                    $(this).addClass("descriptionShowLess");
                    $(this).html(descriptionLesstext);
                }
                $(this).prev().toggle();
                return false;
            });
        });
        ')

    return(discriptionJS)
}
