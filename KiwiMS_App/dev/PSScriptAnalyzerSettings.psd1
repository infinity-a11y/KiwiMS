@{
    ExcludeRules = @(
        # Reports parameters that are only read inside a function, such as
        # $logFile in setup/warmup.ps1, as unused.
        'PSReviewUnusedParameter',

        # These scripts talk to someone watching a console, in colour.
        'PSAvoidUsingWriteHost',

        # Asks for -WhatIf support on script-internal helpers such as Stop-Tree.
        'PSUseShouldProcessForStateChangingFunctions'
    )
}
