#import <Foundation/Foundation.h>

@interface Person : NSObject
@property (nonatomic, strong) NSString *name;
- (void)greet;
@end

@implementation Person
- (void)greet {
    NSLog(@"Hello, %@", self.name);
    NSArray *items = @[@1, @2, @YES];
    size_t n = [items count];
    uint32_t flags = 0;
}
@end
